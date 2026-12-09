//! The command layer (kernel/PLAN.md 4.1, M7): Fellowship's commands answered with the
//! machine payload Fellowship gives (`machine.ml`'s `(state …)`), from the kernel's
//! environment and the proof-state engine.
//!
//! What it copies (recorded in the step traces and in kernel/SPEC.org Parts B and D):
//! - the logic can be set (`lk`, `lj`, `minimal`, `full`) until the first instruction other
//!   than a logic switch, a step or `machine` (`discard all` opens that window again); later
//!   switches are refused with the too-late note, also while a theorem is open, where the
//!   kernel keeps the proof (D-18);
//! - a refusal inside a proof is an error and the state becomes an exception; at the top level
//!   it is a note; a step with no theorem open is a note ("Where is the goal ?");
//! - while no theorem is open the payload shows the last proof's term and focus (`discard
//!   theorem`), or `?1` and 0 after `qed` and `discard all`;
//! - `machine quiet on` leaves the goals, the term and the declarations out of the payload;
//!   `machine` repeats the last messages.
//!
//! `qed` stores a theorem only after the checker has accepted the assembled term, with no
//! site left (SPEC A.6).

use aida_elab::docenv::{referent_qed, DocEnv, EnvError};
use aida_elab::messages::{parse_wording, wording, wording_quiet};
use aida_elab::print::{self, explicit_ctx, explicit_term, Commands};
use aida_elab::tree;
use aida_elab::wrapper::WProof;
use aida_elab::{parse_command, Arg, FCommand};
use aida_kernel::{Cmd, Ctx, Error, Logic, Name, Side, Sigma, SiteKind, Store, Term};

use crate::list::List;
use crate::md5;
use crate::state::{Ambient, Body, ProofState, StepError};

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Mode {
    Idle,
    Subgoals,
    Success,
    Exception,
}

impl Mode {
    fn word(self) -> &'static str {
        match self {
            Mode::Idle => "idle",
            Mode::Subgoals => "subgoals",
            Mode::Success => "success",
            Mode::Exception => "exception",
        }
    }
}

/// One session: what one Fellowship process holds.
#[derive(Clone)]
pub struct Session {
    env: DocEnv,
    /// the signature, copied once per environment, extended and restored by the steps
    sigma: Sigma,
    /// whether the logic can still be set
    window: bool,
    proof: Option<ProofState>,
    mode: Mode,
    /// the proof the payload shows while no theorem is open (`discard theorem` keeps it)
    shown: Option<ProofState>,
    /// the last proof `qed` entered, with the environment it was checked in, for its
    /// certificate (the audit, kernel/PLAN.md §7); printed only when asked
    proved: Option<(ProofState, DocEnv, String)>,
    quiet: bool,
    /// whether the payload lists the declarations (`decls`); the wrapper derives them from the
    /// environment under ACDC_BACKEND=kernel and does not need them
    pub with_decls: bool,
    // A parse error belongs only to its reply. The last read command owns the messages below.
    parse_error: Option<Msg>,
    errors: Vec<Msg>,
    warnings: Vec<Msg>,
    notes: Vec<Msg>,
    affine: Name,
    thesis: Name,
}

/// A message as the payload prints it in normal and in quiet mode (Fellowship formats its
/// messages when it prints the payload: sorts with `→` in quiet mode).
#[derive(Clone, Debug)]
struct Msg {
    plain: String,
    quiet: String,
}

impl From<String> for Msg {
    fn from(text: String) -> Self {
        Msg { quiet: text.clone(), plain: text }
    }
}

impl From<&str> for Msg {
    fn from(text: &str) -> Self {
        Msg::from(text.to_owned())
    }
}

fn kernel_msg(st: &Store, e: &Error, prefix: &str) -> Msg {
    let plain = wording(st, e).unwrap_or_else(|_| format!("{e:?}"));
    let quiet = wording_quiet(st, e).unwrap_or_else(|_| plain.clone());
    Msg { plain: format!("{prefix}{plain}"), quiet: format!("{prefix}{quiet}") }
}

const NO_GOAL: &str = "Where is the goal ?";
const MISUSE: &str = "Tut tut tut. Finish the proof before issuing instructions!";

fn step_message(st: &Store, e: &StepError) -> Msg {
    Msg::from(match e {
        StepError::Kernel(k) => return kernel_msg(st, k, ""),
        StepError::NeedArgs(what) => format!("You need to specify {what}. "),
        StepError::NoArgs => "You don't need to specify any argument.".to_owned(),
        StepError::NoSwitch => "There is only one goal, impossible to switch.".to_owned(),
        StepError::NoGoal => NO_GOAL.to_owned(),
        StepError::ElimCoward => {
            "Cowardly refusing to do something complex to obtain back the same goal.".to_owned()
        }
        StepError::NoElim => "Nothing to elim.".to_owned(),
        StepError::WrongSide(used, other) => match *used {
            "axiom" => format!("{used} closes a proof goal, and this is a refutation goal: use {other}."),
            _ => format!("{used} closes a refutation goal, and this is a proof goal: use {other}."),
        },
    })
}

/// The binders a new goal has beyond the focused goal it replaced (whose list lengths are
/// `before`): the entries in front of its lists, newest first.
fn new_binders(g: &crate::state::Goal, before: (usize, usize, usize)) -> Vec<(Name, &'static str)> {
    let (h, c, v) = before;
    let mut out: Vec<(Name, &'static str)> =
        g.hyps.iter().take(g.hyps.len().saturating_sub(h)).map(|(n, _)| (*n, "hypothesis")).collect();
    out.extend(g.ccls.iter().take(g.ccls.len().saturating_sub(c)).map(|(n, _)| (*n, "conclusion")));
    out.extend(g.vars.iter().take(g.vars.len().saturating_sub(v)).map(|(n, _)| (*n, "variable")));
    out
}

fn logic_words(logic: Logic) -> (&'static str, &'static str) {
    (if logic.minimal { "minimal" } else { "" }, if logic.classical { "classic" } else { "intuitionistic" })
}

/// The names a declaration declares, as written.
fn declared_names(c: &FCommand) -> Vec<Name> {
    match c.args.as_slice() {
        [Arg::LabeledSort(ns, _)] | [Arg::LabeledProp(ns, _)] => ns.clone(),
        _ => Vec::new(),
    }
}

fn quoted(out: &mut String, text: &str) {
    out.push('"');
    out.push_str(text);
    out.push('"');
}

fn messages<'a>(out: &mut String, tag: &str, list: impl IntoIterator<Item = &'a Msg>, quiet: bool) {
    out.push('(');
    out.push_str(tag);
    for m in list {
        out.push(' ');
        quoted(out, if quiet { &m.quiet } else { &m.plain });
    }
    out.push(')');
}

fn entries(out: &mut String, list: &List<(Name, aida_kernel::PropId)>, st: &Store) -> Result<(), Error> {
    let mut first = true;
    for (n, p) in list.iter() {
        if !first {
            out.push(' ');
        }
        first = false;
        out.push_str("((name ");
        quoted(out, st.text(*n)?);
        out.push_str(")(prop ");
        quoted(out, &print::prop(st, *p)?);
        out.push_str(")(visible t))");
    }
    Ok(())
}

impl Session {
    /// A new session: Fellowship starts in `lj`, not minimal (SPEC A.2).
    pub fn new(st: &mut Store) -> Result<Session, Error> {
        Self::from_env(st, DocEnv::new(Logic { classical: false, minimal: false }), true)
    }

    /// A session starting in a derived environment (e.g. a debate session, SPEC E.4).
    pub fn from_env(st: &mut Store, env: DocEnv, window: bool) -> Result<Session, Error> {
        let affine = st.name("_")?;
        let thesis = st.name("thesis")?;
        Ok(Session {
            sigma: env.env().sign.clone(),
            env,
            window,
            proof: None,
            mode: Mode::Idle,
            shown: None,
            proved: None,
            quiet: false,
            with_decls: true,
            parse_error: None,
            errors: Vec::new(),
            warnings: Vec::new(),
            notes: Vec::new(),
            affine,
            thesis,
        })
    }

    /// A private recording begins in this document's current environment. Its commands
    /// cannot change the document until the completed body is submitted to the checker.
    pub fn recording(&self, st: &mut Store) -> Result<Self, Error> {
        let mut branch = Self::new(st)?;
        branch.set_env(self.env.clone());
        branch.window = self.window;
        branch.with_decls = self.with_decls;
        Ok(branch)
    }

    /// Check the recorded body in the receiving document, including declarations made
    /// since recording started. A refusal leaves its environment and open proof intact.
    pub fn finish_recording(&mut self, st: &mut Store, proof: ProofState) -> Result<String, Error> {
        let mut candidate = self.recording(st)?;
        candidate.proof = Some(proof);
        candidate.mode = Mode::Success;
        let reply = if self.proof.is_some() {
            candidate.refuse(MISUSE);
            candidate.payload(st)
        } else {
            candidate.request(st, "qed.")
        };
        if candidate.mode == Mode::Idle {
            *self = candidate;
        } else {
            self.proved = candidate.proved;
        }
        Ok(reply)
    }

    pub fn env(&self) -> &DocEnv {
        &self.env
    }

    pub fn proof(&self) -> Option<&ProofState> {
        self.proof.as_ref()
    }

    pub fn mode(&self) -> Mode {
        self.mode
    }

    /// A refusal of the environment (a declaration, a statement): its message in both forms,
    /// read again from the kernel's error where it has one.
    fn env_msg(&self, _st: &Store, e: EnvError) -> Msg {
        match e.quiet {
            Some(q) => Msg { plain: e.message, quiet: q },
            None => Msg::from(e.message),
        }
    }

    fn set_env(&mut self, env: DocEnv) {
        self.sigma = env.env().sign.clone();
        self.env = env;
    }

    /// A refusal: an error inside a proof (the state becomes an exception), a note outside.
    fn refuse(&mut self, message: impl Into<Msg>) {
        let message = message.into();
        if self.proof.is_some() {
            self.errors.push(message);
            self.mode = Mode::Exception;
        } else {
            self.notes.push(message);
        }
    }

    /// One command, as Fellowship receives it: the payload of its reply.
    pub fn request(&mut self, st: &mut Store, text: &str) -> String {
        self.proved = None;
        match parse_command(st, text) {
            Ok(c) => {
                self.parse_error = None;
                // `machine` repeats the messages of the last read command
                if c.verb != "machine" {
                    self.errors.clear();
                    self.warnings.clear();
                    self.notes.clear();
                }
                self.command(st, text, &c);
            }
            Err(e) => {
                // Point to the token the reader could not consume.
                let at = match &e {
                    aida_elab::ParseError::Lexical { at, .. } | aida_elab::ParseError::Syntax { at, .. } => *at,
                    aida_elab::ParseError::Store(_) => 0,
                };
                self.parse_error = Some(Msg::from(format!("Line 1, character {at}: {}", parse_wording(&e))));
            }
        }
        self.payload(st)
    }

    fn command(&mut self, st: &mut Store, text: &str, c: &FCommand) {
        let verb = c.verb.as_str();
        match verb {
            "lk" | "lj" | "minimal" | "full" => return self.logic_switch(st, c),
            "machine" => return self.machine(st, c),
            "axiom" | "moxia" | "cut" | "elim" | "by default" | "idtac" => return self.step(st, c),
            _ => {}
        }
        self.window = false;
        match verb {
            "declare" | "deny" => self.declare(st, text, c),
            "theorem" | "antitheorem" => self.open(st, text),
            "next" | "prev" => self.switch(st, c, verb == "next"),
            "qed" => self.qed(st, c),
            "discard theorem" => self.discard_theorem(st, c),
            "discard all" => self.discard_all(),
            other => self.refuse(format!("The instruction {other} is not part of AIDA's kernel (DIVERGENCES D-10).")),
        }
    }

    fn logic_switch(&mut self, st: &Store, c: &FCommand) {
        if !c.args.is_empty() {
            return self.refuse(step_message(st, &StepError::NoArgs));
        }
        if !self.window || self.proof.is_some() {
            // a theorem open stays open (D-18); the note is Fellowship's, with its spaces:
            // "Current logic:  classic  sequent calculus.", "… minimal  classic  …"
            let (m, l) = logic_words(self.env.logic());
            let m = if m.is_empty() { String::new() } else { format!("{m} ") };
            self.notes.push(Msg::from(format!(
                "Only the first instructions can be used to specify a logical setting. Current logic: {m} {l}  sequent calculus."
            )));
            return;
        }
        let mut logic = self.env.logic();
        match c.verb.as_str() {
            "lk" => logic.classical = true,
            "lj" => logic.classical = false,
            "minimal" => logic.minimal = true,
            _ => logic.minimal = false,
        }
        let env = self.env.with_logic(logic);
        self.set_env(env);
        let (m, l) = logic_words(logic);
        let m = if m.is_empty() { String::new() } else { format!("{m} ") };
        self.notes.push(Msg::from(format!("Current logic: {m}{l} sequent calculus.")));
    }

    /// `machine quiet on.` / `machine quiet off.`: the messages of the last reply are kept.
    fn machine(&mut self, st: &Store, c: &FCommand) {
        if let [Arg::Ident(q), Arg::Ident(v)] = c.args.as_slice() {
            if st.text(*q).ok() == Some("quiet") {
                match st.text(*v).ok() {
                    Some("on") => self.quiet = true,
                    Some("off") => self.quiet = false,
                    _ => {}
                }
            }
        }
    }

    fn declare(&mut self, st: &mut Store, text: &str, c: &FCommand) {
        if self.proof.is_some() {
            return self.refuse(MISUSE.to_owned());
        }
        match self.env.command(st, text) {
            Ok(env) => {
                self.set_env(env);
                let names: Vec<&str> = declared_names(c).iter().filter_map(|n| st.text(*n).ok()).collect();
                self.notes.push(Msg::from(format!("{} defined.", names.join(","))));
            }
            Err(e) => self.notes.push(self.env_msg(st, e)),
        }
    }

    fn open(&mut self, st: &mut Store, text: &str) {
        if self.proof.is_some() {
            return self.refuse(MISUSE.to_owned());
        }
        match self.env.statement(st, text) {
            Ok(read) => {
                self.proof = Some(ProofState::open(read));
                self.shown = None;
                self.mode = Mode::Subgoals;
            }
            Err(e) => self.notes.push(self.env_msg(st, e)),
        }
    }

    fn step(&mut self, st: &mut Store, c: &FCommand) {
        let Some(proof) = self.proof.as_ref() else {
            return self.notes.push(Msg::from(NO_GOAL));
        };
        let logic = self.env.logic();
        // the focused goal's list lengths and place: a step's new goals replace it there, and
        // their lists extend its lists at the front (D-04, D-17: only new binders are looked at)
        let before = proof.focused().map(|g| (g.hyps.len(), g.ccls.len(), g.vars.len())).unwrap_or_default();
        let (at, old_len) = (proof.focus.saturating_sub(1), proof.goals.len());
        let result = {
            let mut amb = Ambient { st, env: self.env.env(), logic, sigma: &mut self.sigma, affine: self.affine };
            proof.step(&mut amb, c)
        };
        match result {
            Ok(next) => {
                let made = (next.goals.len() + 1).saturating_sub(old_len);
                let new_goals: Vec<_> = next.goals.iter().skip(at).take(made).cloned().collect();
                self.warn_registered_names(st, before, &new_goals);
                self.mode = if next.goals.is_empty() { Mode::Success } else { Mode::Subgoals };
                self.proof = Some(next);
            }
            Err(e) => {
                let message = step_message(st, &e);
                self.refuse(message);
            }
        }
    }

    /// D-04 and D-17 (decided by the author 2026-12-09: kept, with a warning): a binder a step
    /// introduces that takes the name of a theorem or a denial.  A hypothesis hides a theorem
    /// of its name from `axiom`, a conclusion a denial of its name from `moxia`; a first-order
    /// variable hides nothing, but reads like the theorem in the term.
    fn warn_registered_names(&mut self, st: &Store, before: (usize, usize, usize), made: &[std::sync::Arc<crate::state::Goal>]) {
        let env = self.env.env();
        let mut warned: Vec<Name> = Vec::new();
        for g in made {
            for (x, what) in new_binders(g, before) {
                if warned.contains(&x) {
                    continue;
                }
                let (theorem, denial) = (env.thms.contains_key(&x), env.mox.contains_key(&x));
                if !(theorem || denial) {
                    continue;
                }
                warned.push(x);
                let Ok(name) = st.text(x) else { continue };
                let registered = if theorem { "theorem" } else { "denial" };
                let hides = match what {
                    "hypothesis" if theorem => format!(", and hides it from axiom {name}"),
                    "conclusion" if denial => format!(", and hides it from moxia {name}"),
                    _ => String::new(),
                };
                self.warnings.push(Msg::from(format!(
                    "The {what} {name} takes the name of the {registered} {name}{hides}."
                )));
            }
        }
    }

    fn switch(&mut self, st: &Store, c: &FCommand, forward: bool) {
        let Some(proof) = self.proof.as_ref() else {
            return self.notes.push(Msg::from(NO_GOAL));
        };
        if !c.args.is_empty() {
            return self.refuse(step_message(st, &StepError::NoArgs));
        }
        match proof.switched(forward) {
            Ok(next) => {
                self.proof = Some(next);
                self.mode = Mode::Subgoals;
            }
            Err(e) => {
                let message = step_message(st, &e);
                self.refuse(message);
            }
        }
    }

    fn qed(&mut self, st: &mut Store, c: &FCommand) {
        let Some(proof) = self.proof.as_ref() else {
            return self.notes.push(Msg::from("Quid erat demonstrandum?"));
        };
        if !proof.goals.is_empty() {
            return self.refuse(MISUSE.to_owned());
        }
        if !c.args.is_empty() {
            // an argument: No_args right after a successful step, Instr_misuse after a refusal
            if self.mode == Mode::Success {
                return self.refuse(step_message(st, &StepError::NoArgs));
            }
            return self.refuse(MISUSE.to_owned());
        }
        let read = proof.statement.clone();
        if !read.refs.is_empty() {
            let e = referent_qed(st, &read.refs);
            return self.refuse(e.message);
        }
        // the checker decides: the assembled term, with no site left (SPEC A.6); only its
        // `Checked` enters the environment
        let checked = match proof.body() {
            Ok(Body::Proof(t)) => self.env.check_body(st, &read, aida_kernel::Body::Proof(&t)),
            Ok(Body::Refutation(e)) => self.env.check_body(st, &read, aida_kernel::Body::Refutation(&e)),
            Err(e) => Err(EnvError::kernel(st, &e)),
        };
        let checked = match checked {
            Ok(c) => c,
            Err(e) if e.code == "Instr_misuse" => return self.refuse(MISUSE.to_owned()),
            Err(e) => {
                self.proved = Some((proof.clone(), self.env.clone(), format!("refused {}", e.code)));
                let prefix = "The kernel refuses the proof: ";
                let quiet = e.quiet.clone().unwrap_or_else(|| e.message.clone());
                return self.refuse(Msg { plain: format!("{prefix}{}", e.message), quiet: format!("{prefix}{quiet}") });
            }
        };
        let before = self.env.clone();
        match self.env.enter_theorem(st, checked) {
            Ok(env) => {
                self.set_env(env);
                self.proved = self.proof.take().map(|p| (p, before, "accepted strict".to_owned()));
                let name = st.text(read.name).unwrap_or("?").to_owned();
                self.shown = None;
                self.mode = Mode::Idle;
                self.notes.push(Msg::from(format!("{name} defined.")));
            }
            Err(EnvError { message, .. }) => self.refuse(message),
        }
    }

    fn discard_theorem(&mut self, st: &Store, c: &FCommand) {
        if self.proof.is_none() {
            return self.notes.push(Msg::from(NO_GOAL));
        }
        if !c.args.is_empty() {
            return self.refuse(step_message(st, &StepError::NoArgs));
        }
        // the payload keeps showing the dropped proof's term and focus
        self.shown = self.proof.take();
        self.mode = Mode::Idle;
        self.notes.push(Msg::from("Pulling out: trashing the current proof."));
    }

    fn discard_all(&mut self) {
        let logic = self.env.logic();
        self.set_env(DocEnv::new(logic));
        self.proof = None;
        self.shown = None;
        self.mode = Mode::Idle;
        self.window = true;
        self.notes.push(Msg::from("Pulling out. Prover reset."));
    }

    // -- the payload ---------------------------------------------------------------------

    /// The certificate of the most recent command if it submitted a complete body to the checker.
    pub fn certificate(&self, st: &Store) -> Result<Option<String>, Error> {
        let Some((proof, env, verdict)) = &self.proved else { return Ok(None) };
        let read = &proof.statement;
        let logic = env.logic();
        let name = st.text(read.name)?;
        let mut out = String::from("aida-certificate 1\n");
        out.push_str(&format!("id engine-{name}\n"));
        out.push_str(&format!(
            "logic {} {}\n",
            if logic.classical { "lk" } else { "lj" },
            if logic.minimal { "minimal" } else { "full" }
        ));
        for line in env.commands(st).map_err(|_| Error::Corrupt("declarations"))? {
            out.push_str(&line);
            out.push('\n');
        }
        let (verb, side) = match read.side {
            Side::Right => ("theorem", "proof"),
            Side::Left => ("antitheorem", "refutation"),
        };
        out.push_str(&format!("statement {verb} {name} : ({}).\n", print::prop_command(st, read.written)?));
        out.push_str(&format!("side {side}\nterm-origin caller\n"));
        let term = match proof.body()? {
            Body::Proof(t) => explicit_term(st, &t, Commands::Kernel)?,
            Body::Refutation(e) => explicit_ctx(st, &e, Commands::Kernel)?,
        };
        out.push_str(&format!("term {term}\nverdict {verdict}\n"));
        Ok(Some(out))
    }

    /// The term of a proof as Fellowship prints it, in its root wrapper (SPEC F.5).
    pub fn term_text(&self, st: &Store, proof: &ProofState) -> Result<String, Error> {
        let p = proof.statement.prop;
        let thesis = self.thesis;
        match proof.body()? {
            Body::Proof(t) => {
                let root = Term::Mu(thesis, p, Box::new(Cmd { term: t, formula: p, ctx: Ctx::Var(thesis) }));
                explicit_term(st, &root, Commands::Fellowship)
            }
            Body::Refutation(e) => {
                let root = Ctx::MuTilde(thesis, p, Box::new(Cmd { term: Term::Var(thesis), formula: p, ctx: e }));
                explicit_ctx(st, &root, Commands::Fellowship)
            }
        }
    }

    /// The proof whose term the last reply's payload prints, if any, and the root's name: what
    /// [`Session::tree_of`] needs, kept by the caller as the reply's `proof-term-tree`.
    pub fn shown_proof(&self) -> Option<(ProofState, Name)> {
        self.proof.as_ref().or(self.shown.as_ref()).map(|p| (p.clone(), self.thesis))
    }

    /// The term of `proof` in its root wrapper (as [`Session::term_text`] prints it) as the
    /// wrapper's tree (PLAN 4.4, `proof-term-tree`; `aida_elab::tree`).
    pub fn tree_of(st: &Store, thesis: Name, proof: &ProofState) -> Result<WProof, String> {
        let p = proof.statement.prop;
        match proof.body().map_err(|e| format!("{e:?}"))? {
            Body::Proof(t) => {
                let root = Term::Mu(thesis, p, Box::new(Cmd { term: t, formula: p, ctx: Ctx::Var(thesis) }));
                tree::proof(st, &root)
            }
            Body::Refutation(e) => {
                let root = Ctx::MuTilde(thesis, p, Box::new(Cmd { term: Term::Var(thesis), formula: p, ctx: e }));
                tree::refutation(st, &root)
            }
        }
    }

    /// The machine payload of the last reply.
    pub fn payload(&self, st: &Store) -> String {
        match self.payload_of(st) {
            Ok(text) => text,
            Err(e) => format!(
                "(state (mode exception)(current-goal-index 0)(messages (errors \"Internal error: {e:?}\") (warnings) (notes)))"
            ),
        }
    }

    fn payload_of(&self, st: &Store) -> Result<String, Error> {
        let open = self.proof.as_ref();
        let shown = open.or(self.shown.as_ref());
        let focus = shown.map_or(0, |p| p.focus);
        let mut out = format!("(state (mode {})(current-goal-index {focus})", self.mode.word());
        if !self.quiet {
            out.push_str("(goals ");
            if let Some(proof) = open {
                for (i, g) in proof.goals.iter().enumerate() {
                    if i > 0 {
                        out.push(' ');
                    }
                    out.push_str("(goal (meta ");
                    quoted(&mut out, &g.meta);
                    out.push_str(")(kind ");
                    out.push_str(if g.kind == SiteKind::Delegation { "delegation" } else { "goal" });
                    out.push_str(")(side ");
                    out.push_str(if g.side == Side::Right { "rhs" } else { "lhs" });
                    out.push_str(")(active-prop ");
                    quoted(&mut out, &print::prop(st, g.prop)?);
                    out.push_str(")(hyps ");
                    entries(&mut out, &g.hyps, st)?;
                    out.push_str(")(ccls ");
                    entries(&mut out, &g.ccls, st)?;
                    out.push_str(")(env ");
                    for (j, (n, s)) in g.vars.iter().enumerate() {
                        if j > 0 {
                            out.push(' ');
                        }
                        out.push_str("((name ");
                        quoted(&mut out, st.text(*n)?);
                        out.push_str(")(sort ");
                        quoted(&mut out, &print::sort(st, *s)?);
                        out.push_str("))");
                    }
                    out.push_str("))");
                }
            }
            out.push(')');
            let term = match shown {
                Some(p) => self.term_text(st, p)?,
                None => "?1".to_owned(),
            };
            out.push_str("(proof-term ");
            quoted(&mut out, &term);
            out.push_str(")(proof-term-hash ");
            quoted(&mut out, &md5::hex(term.as_bytes()));
            out.push(')');
            if self.with_decls {
                out.push_str("(decls ");
                out.push_str(&self.decls(st)?);
                out.push(')');
            }
        }
        out.push_str("(messages ");
        messages(&mut out, "errors", self.parse_error.iter().chain(&self.errors), self.quiet);
        out.push(' ');
        messages(&mut out, "warnings", &self.warnings, self.quiet);
        out.push(' ');
        let notes = if self.parse_error.is_some() { &[][..] } else { self.notes.as_slice() };
        messages(&mut out, "notes", notes, self.quiet);
        out.push_str("))");
        Ok(out)
    }

    /// The declarations as the payload lists them: the sorts, the axioms and theorems, the
    /// denials, each by name in byte order (Fellowship lists its denials in another order;
    /// the shadow comparison takes them as a set).
    fn decls(&self, st: &Store) -> Result<String, Error> {
        let all = self.env.declarations(st).map_err(|_| Error::Corrupt("declarations"))?;
        let mut out = String::new();
        for kind in ["sort", "prop", "moxia"] {
            let mut these: Vec<&(String, &str, String)> = all.iter().filter(|d| d.1 == kind).collect();
            these.sort_by(|a, b| a.0.cmp(&b.0));
            for (name, kind, text) in these {
                if !out.is_empty() {
                    out.push(' ');
                }
                out.push_str("((name ");
                quoted(&mut out, name);
                out.push_str(")(kind ");
                out.push_str(kind);
                out.push_str(if *kind == "sort" { ")(sort " } else { ")(prop " });
                quoted(&mut out, text);
                out.push_str("))");
            }
        }
        Ok(out)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn run(s: &mut Session, st: &mut Store, commands: &[&str]) -> String {
        let mut last = String::new();
        for c in commands {
            last = s.request(st, c);
        }
        last
    }

    /// After every step, the tree built from the term equals the wrapper grammar's reading of
    /// the printed term (PLAN 4.4, `proof-term-tree`).
    #[test]
    fn the_tree_is_the_reading_of_the_printed_term() -> Result<(), Error> {
        use aida_elab::wrapper::{parse_wrapper, Wrapper};
        let scripts: &[&[&str]] = &[
            &["declare A, B : bool.", "theorem t : (A -> B -> A).", "elim x.", "elim y.", "axiom x."],
            &["declare A, B : bool.", "declare ab : (A -> B).", "declare a : (A).", "theorem t : (B).",
              "cut (A -> B) h.", "axiom ab.", "elim h.", "axiom a.", "axiom h."],
            &["declare N : type.", "declare P : N -> bool.", "declare c : N.",
              "theorem t : (forall x:N, P x -> exists y:N, P y).", "elim x.", "elim h.", "elim [x].", "axiom h."],
            &["declare N : type.", "declare P : N -> bool.", "declare c : N.", "declare f : N -> N.",
              "declare h : (forall x:N, P x).", "theorem t : (P (f c)).", "cut (forall x:N, P x) k.",
              "axiom h.", "elim [f c]."],
            &["declare A, B : bool.", "declare a : (A).", "antitheorem u : (A -> B).", "elim.", "axiom a."],
            &["declare A, B : bool.", "deny d : (B).", "theorem t : (A - B).", "elim.", "moxia d."],
            &["lk.", "declare A : bool.", "theorem em : (A -> ~ ~A).", "elim a.", "elim.", "elim."],
        ];
        for script in scripts {
            let mut st = Store::new();
            let mut s = Session::new(&mut st)?;
            for c in script.iter() {
                s.request(&mut st, c);
                let Some((proof, thesis)) = s.shown_proof() else { continue };
                let text = s.term_text(&st, &proof)?;
                let start = if text.starts_with(";:'") { "context" } else { "term" };
                let read = parse_wrapper(&text, start);
                let built = Session::tree_of(&st, thesis, &proof);
                match (read, built) {
                    (Ok(Wrapper::Proof(r)), Ok(b)) => assert_eq!(r, b, "after `{c}`: {text}"),
                    (r, b) => assert!(r.is_err() && b.is_err(), "after `{c}`: {text}: {r:?} / {b:?}"),
                }
            }
        }
        Ok(())
    }

    /// D-04, D-17 (plan item 37): a binder a step introduces that takes the name of a theorem
    /// or a denial is warned about once, at that step; binders inherited from earlier are not.
    #[test]
    fn a_binder_named_like_a_theorem_is_warned_about_at_its_step() -> Result<(), Error> {
        let mut st = Store::new();
        let mut s = Session::new(&mut st)?;
        run(&mut s, &mut st, &["lk.", "declare A, B : bool.", "declare ax : (A).", "deny d : (B).",
                                "theorem t : (A -> A)."]);
        let hidden = s.request(&mut st, "elim ax.");
        assert!(hidden.contains("The hypothesis ax takes the name of the theorem ax, and hides it from axiom ax."), "{hidden}");
        let later = s.request(&mut st, "cut (B) d.");
        assert!(later.contains("The conclusion d takes the name of the denial d, and hides it from moxia d."), "{later}");
        assert!(!later.contains("hypothesis ax"), "{later}");
        let plain = s.request(&mut st, "axiom ax.");
        assert!(plain.contains("(warnings)"), "{plain}");
        Ok(())
    }

    #[test]
    fn parse_errors_only_affect_their_own_reply() -> Result<(), Error> {
        let mut st = Store::new();
        let mut s = Session::new(&mut st)?;
        let parse = "Line 1, character 8: Parse error: syntactical analysis.";
        let note = run(&mut s, &mut st, &["machine quiet on.", "declare A : bool."]);
        assert!(note.contains("(notes \"A defined.\")"));
        for bad in ["theorem minimal : (A).", "theorem all : (A)."] {
            let reply = s.request(&mut st, bad);
            assert!(reply.ends_with(&format!("(messages (errors \"{parse}\") (warnings) (notes)))")), "{reply}");
        }
        assert_eq!(s.request(&mut st, "machine quiet on."), note);

        let refusal = run(&mut s, &mut st, &["theorem t : (A).", "axiom."]);
        for bad in ["theorem all : (A).", "theorem minimal : (A)."] {
            assert_eq!(s.request(&mut st, bad), refusal.replace("(errors ", &format!("(errors \"{parse}\" ")));
        }
        assert_eq!(s.request(&mut st, "machine quiet on."), refusal);
        Ok(())
    }

    #[test]
    fn qed_stores_nothing_the_checker_refuses() -> Result<(), Error> {
        let mut st = Store::new();
        let mut s = Session::new(&mut st)?;
        run(&mut s, &mut st, &["lk.", "declare A, B : bool.", "theorem t : (A -> B).", "elim x."]);
        // a wrong step: the goal B closed by the hypothesis x, which proves A
        let x = st.name("x")?;
        let wrong = s.proof().map(|p| p.closed_unchecked(x)).ok_or(Error::Corrupt("no proof"))?;
        assert!(wrong.goals.is_empty());
        s.proof = Some(wrong);
        s.mode = Mode::Success;
        let reply = s.request(&mut st, "qed.");
        assert!(reply.contains("(mode exception)"), "{reply}");
        assert!(reply.contains("The kernel refuses the proof: This is not trivial. Work some more."), "{reply}");
        let names: Vec<String> = s.env().declarations(&st).map_err(|_| Error::Corrupt("decls"))?.into_iter().map(|d| d.0).collect();
        assert!(!names.contains(&"t".to_owned()), "{names:?}");
        let cert = s.certificate(&st)?.ok_or(Error::Corrupt("no refused certificate"))?;
        assert!(cert.contains("verdict refused Not_trivial"), "{cert}");
        // the right step is accepted
        let reply = run(&mut s, &mut st, &["discard theorem.", "theorem u : (A -> A).", "elim x.", "axiom x.", "qed."]);
        assert!(reply.contains("(notes \"u defined.\")"), "{reply}");
        Ok(())
    }

    #[test]
    fn the_certificate_of_a_qed_is_accepted_again() -> Result<(), Error> {
        let mut st = Store::new();
        let mut s = Session::new(&mut st)?;
        assert_eq!(s.certificate(&st)?, None);
        run(
            &mut s,
            &mut st,
            &["lk.", "declare N : type.", "declare P : N -> bool.", "declare A, B : bool.", "declare ax : (A -> B).",
              "deny d : (B).", "theorem t : (A -> (forall x:N, P[x] -> P[x])).", "elim a.", "elim x.", "elim h.",
              "axiom h.", "qed."],
        );
        let theorem = s.certificate(&st)?.ok_or(Error::Corrupt("no certificate"))?;
        let report = aida_elab::cert::check_certificate(&theorem, aida_elab::root::Origin::Caller);
        assert!(report.is_ok(), "{report:?}\n{theorem}");
        run(&mut s, &mut st, &["antitheorem u : (B).", "moxia d.", "qed."]);
        let cert = s.certificate(&st)?.ok_or(Error::Corrupt("no certificate"))?;
        assert!(cert.contains("statement antitheorem u : (B).") && cert.contains("deny d : (B)."), "{cert}");
        assert!(cert.contains("declare t : (A->(forall x:N,P[x]->P[x]))."), "{cert}");
        let report = aida_elab::cert::check_certificate(&cert, aida_elab::root::Origin::Caller);
        assert!(report.is_ok(), "{report:?}\n{cert}");
        Ok(())
    }

    #[test]
    fn the_payload_is_fellowships() -> Result<(), Error> {
        let mut st = Store::new();
        let mut s = Session::new(&mut st)?;
        let reply = run(&mut s, &mut st, &["lk.", "declare A, B : bool.", "theorem t : (A -> (B -> A)).", "elim x."]);
        // recorded from Fellowship (kernel/reviews/G5-evidence: the replay of the traces)
        assert_eq!(
            reply,
            "(state (mode subgoals)(current-goal-index 1)(goals (goal (meta \"1.1\")(kind goal)(side rhs)(active-prop \"B->A\")(hyps ((name \"x\")(prop \"A\")(visible t)))(ccls )(env )))(proof-term \";:thesis:A->B->A.<\\x:A.?1.1||thesis>\")(proof-term-hash \"05d5300830114d13ca26da131354b079\")(decls ((name \"A\")(kind sort)(sort \"bool\")) ((name \"B\")(kind sort)(sort \"bool\")))(messages (errors) (warnings) (notes)))"
        );
        Ok(())
    }
}
