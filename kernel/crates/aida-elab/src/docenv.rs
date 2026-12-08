//! The wrapper's environments (SPEC E.4, M6): the kernel's `Env` in a logic, with the declared
//! names in the order they were declared, and the operations the Python module offers on it.
//! An environment never changes: each operation returns a new one or a refusal, with the code
//! of SPEC Part D and Fellowship's wording.  AI-written (Claude Opus 5.5); GPL-3.0-only.

use aida_kernel::{check_statement, Env, Error, Logic, Name, PropId, Side, Site, SortId, Store};

use crate::cert::{code, evaluate, site_text};
use crate::derived::eliminate_negation;
use crate::elaborate::Statement;
use crate::messages::wording;
use crate::referents::referent_env;
use crate::root::Origin;
use crate::{parse_command, print, Arg};

/// A refusal: the code of SPEC Part D and Fellowship's wording of it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct EnvError {
    pub code: String,
    pub message: String,
    /// the wording of Fellowship's payload in quiet mode, where it differs (sorts with `→`)
    pub quiet: Option<String>,
}

impl EnvError {
    pub fn new(code: &str, message: impl Into<String>) -> Self {
        Self { code: code.to_owned(), message: message.into(), quiet: None }
    }

    /// A refusal of the kernel's, with its code and Fellowship's wording.
    pub fn kernel(st: &Store, e: &Error) -> Self {
        let message = wording(st, e).unwrap_or_else(|_| format!("{e:?}"));
        let quiet = crate::messages::wording_quiet(st, e).ok().filter(|q| *q != message);
        Self { quiet, ..Self::new(code(e), message) }
    }
}

type R<T> = Result<T, EnvError>;

/// What a declared name is, as Fellowship's `decls` payload names it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Kind {
    Sort,
    Prop,
    Moxia,
}

impl Kind {
    pub fn word(self) -> &'static str {
        match self {
            Kind::Sort => "sort",
            Kind::Prop => "prop",
            Kind::Moxia => "moxia",
        }
    }
}

#[derive(Clone, Copy)]
enum Shown {
    Sort(SortId),
    /// the proposition as written, before a negation is read as an implication
    Prop(PropId),
}

#[derive(Clone)]
struct Entry {
    name: Name,
    kind: Kind,
    shown: Shown,
}

/// A statement read against an environment (SPEC A.6).
#[derive(Clone, Debug)]
pub struct Read {
    pub name: Name,
    pub side: Side,
    /// the proposition the checker works with (a negation read as an implication)
    pub prop: PropId,
    /// the proposition as written
    pub written: PropId,
    pub refs: Vec<(Name, SortId)>,
}

/// Referent_qed (SPEC Part D) for a statement about these referents, in Fellowship's words:
/// "referent ?x" for one, "referents ?x, ?y" for more.
pub fn referent_qed(st: &Store, refs: &[(Name, SortId)]) -> EnvError {
    let names: Result<Vec<&str>, Error> = refs.iter().map(|(n, _)| st.text(*n)).collect();
    let names = match names {
        Ok(names) => names.join(", "),
        Err(e) => return EnvError::kernel(st, &e),
    };
    let plural = if refs.len() > 1 { "s" } else { "" };
    EnvError::new(
        "Referent_qed",
        format!(
            "This proof is about the discourse referent{plural} {names}, a pseudo-constant: it cannot be \
             registered. Discard it (discard theorem)."
        ),
    )
}

/// A statement whose body the checker has accepted strict (no site, no referent): the only
/// value [`DocEnv::enter_theorem`] takes.  It is made only by a successful check in this module
/// ([`DocEnv::check_body`], [`DocEnv::add_theorem`]), so no caller can enter a statement the
/// checker has not accepted (G5 review, finding 4).
pub struct Checked {
    read: Read,
}

/// The kernel's environment in a logic, with its declarations in order (SPEC E.4).
#[derive(Clone)]
pub struct DocEnv {
    env: Env,
    logic: Logic,
    entries: Vec<Entry>,
}

impl DocEnv {
    /// The empty environment in a logic.
    pub fn new(logic: Logic) -> Self {
        Self { env: Env::new(), logic, entries: Vec::new() }
    }

    pub fn logic(&self) -> Logic {
        self.logic
    }

    /// The same declarations in another logic (a logic switch at the head of a document).
    pub fn with_logic(&self, logic: Logic) -> DocEnv {
        DocEnv { env: self.env.clone(), logic, entries: self.entries.clone() }
    }

    /// A derived environment in `logic` holding only the selected `(name, kind)` declarations
    /// from this environment, in their declaration order, without replaying commands (SPEC E.4).
    pub fn derive(&self, st: &mut Store, selected: &[(String, String)], logic: Logic) -> R<DocEnv> {
        let mut wanted: Vec<(Name, Kind)> = Vec::with_capacity(selected.len());
        for (name, kind_str) in selected {
            let n = st.name(name).map_err(|e| EnvError::kernel(st, &e))?;
            let kind = match kind_str.as_str() {
                "sort" => Kind::Sort,
                "prop" => Kind::Prop,
                "moxia" => Kind::Moxia,
                other => return Err(EnvError::new("Parse_error", format!("unknown declaration kind: {other}"))),
            };
            wanted.push((n, kind));
        }
        let mut next = DocEnv::new(logic);
        for entry in &self.entries {
            if !wanted.iter().any(|&(n, k)| n == entry.name && k == entry.kind) {
                continue;
            }
            match (entry.kind, entry.shown) {
                (Kind::Sort, Shown::Sort(s)) => {
                    next.env.declare_sorts(st, &[entry.name], s).map_err(|e| EnvError::kernel(st, &e))?;
                }
                (Kind::Prop, Shown::Prop(_)) => {
                    let Some(&p) = self.env.thms.get(&entry.name) else {
                        return Err(EnvError::new("Internal_error", "missing theorem in environment"));
                    };
                    next.env.declare_axiom(st, entry.name, p).map_err(|e| EnvError::kernel(st, &e))?;
                }
                (Kind::Moxia, Shown::Prop(_)) => {
                    let Some(&p) = self.env.mox.get(&entry.name) else {
                        return Err(EnvError::new("Internal_error", "missing denial in environment"));
                    };
                    next.env.deny(st, entry.name, p).map_err(|e| EnvError::kernel(st, &e))?;
                }
                _ => return Err(EnvError::new("Internal_error", "corrupt declaration entry")),
            }
            next.entries.push(entry.clone());
        }
        if next.entries.len() != wanted.len() {
            for (n, k) in &wanted {
                if !next.entries.iter().any(|e| e.name == *n && e.kind == *k) {
                    let text = st.text(*n).unwrap_or("?");
                    return Err(EnvError::new("Undefined", format!("Symbol {text} undefined.")));
                }
            }
        }
        Ok(next)
    }

    /// The kernel's environment, for the checker.
    pub fn env(&self) -> &Env {
        &self.env
    }

    fn enter(&mut self, name: Name, kind: Kind, shown: Shown) {
        match self.entries.iter_mut().find(|e| e.name == name && e.kind == kind) {
            Some(e) => e.shown = shown, // replaced silently, the first place kept (D-08)
            None => self.entries.push(Entry { name, kind, shown }),
        }
    }

    /// `declare x1,..,xn : S.`, `declare a : (P).` or `deny d : (P).` (SPEC A.7).
    pub fn command(&self, st: &mut Store, text: &str) -> R<DocEnv> {
        let c = parse_command(st, text).map_err(|e| EnvError::new("Parse_error", crate::messages::parse_wording(&e)))?;
        let mut next = self.clone();
        match (c.verb.as_str(), c.args.as_slice()) {
            ("declare", [Arg::LabeledSort(ns, s)]) => {
                next.env.declare_sorts(st, ns, *s).map_err(|e| EnvError::kernel(st, &e))?;
                for &n in ns {
                    next.enter(n, Kind::Sort, Shown::Sort(*s));
                }
            }
            (verb @ ("declare" | "deny"), [Arg::LabeledProp(ns, p)]) if ns.len() == 1 => {
                let Some(&n) = ns.first() else {
                    return Err(EnvError::new("Parse_error", "a declaration without a name"));
                };
                let read = eliminate_negation(st, *p).map_err(|e| EnvError::kernel(st, &e))?;
                let (kind, done) = if verb == "declare" {
                    (Kind::Prop, next.env.declare_axiom(st, n, read))
                } else {
                    (Kind::Moxia, next.env.deny(st, n, read))
                };
                done.map_err(|e| EnvError::kernel(st, &e))?;
                next.enter(n, kind, Shown::Prop(*p));
            }
            _ => return Err(EnvError::new("Parse_error", format!("not an environment command: {}", text.trim()))),
        }
        Ok(next)
    }

    /// A statement line (`theorem NAME : (P).`, `antitheorem …`, with its referents) read
    /// against this environment (SPEC A.6).
    pub fn statement(&self, st: &mut Store, line: &str) -> R<Read> {
        let c = parse_command(st, line).map_err(|e| EnvError::new("Parse_error", crate::messages::parse_wording(&e)))?;
        let side = match c.verb.as_str() {
            "theorem" => Side::Right,
            "antitheorem" => Side::Left,
            _ => return Err(EnvError::new("Parse_error", "expected theorem or antitheorem")),
        };
        let (ns, written, given) = match c.args.as_slice() {
            [Arg::LabeledProp(ns, p)] => (ns, *p, None),
            [Arg::LabeledRefProp(ns, refs, p)] => (ns, *p, Some(refs.as_slice())),
            _ => return Err(EnvError::new("Parse_error", "expected one named statement")),
        };
        let (Some(&name), 1) = (ns.first(), ns.len()) else {
            return Err(EnvError::new("Parse_error", "expected one named statement"));
        };
        let refs = referent_env(st, written, given, &self.env.sign).map_err(|e| EnvError::kernel(st, &e))?;
        let prop = eliminate_negation(st, written).map_err(|e| EnvError::kernel(st, &e))?;
        let mut env = self.env.clone();
        env.check_statement(st, prop, &refs).map_err(|e| EnvError::kernel(st, &e))?;
        Ok(Read { name, side, prop, written, refs })
    }

    fn run(&self, st: &mut Store, read: &Read, term: &str, origin: Origin) -> R<Result<Vec<Site>, aida_kernel::Refusal>> {
        let statement =
            Statement { env: &self.env, logic: self.logic, side: read.side, prop: read.prop, refs: &read.refs };
        evaluate(st, &statement, term, origin).map_err(|why| EnvError::new("Parse_error", why))
    }

    /// The statement and term checked as a certificate's (SPEC E.4): the verdict in a
    /// certificate's words and the site lines.
    pub fn check(&self, st: &mut Store, statement: &str, term: &str, origin: Origin) -> R<(String, Vec<String>)> {
        let read = self.statement(st, statement)?;
        match self.run(st, &read, term, origin)? {
            Ok(sites) => {
                let verdict = if sites.is_empty() && read.refs.is_empty() { "accepted strict" } else { "accepted" };
                let lines: Result<Vec<String>, String> = sites.iter().map(|s| site_text(st, s)).collect();
                Ok((verdict.to_owned(), lines.map_err(|e| EnvError::new("Internal_error", e))?))
            }
            Err(r) => {
                let path = r.path.iter().map(u32::to_string).collect::<Vec<_>>().join(".");
                let at = if path.is_empty() { "root".to_owned() } else { path };
                Ok((format!("refused {} at {at}", code(&r.error)), Vec::new()))
            }
        }
    }

    /// The statement entered as a theorem (antitheorem: a denial) if its term is accepted
    /// strict (SPEC E.4, A.6).
    pub fn add_theorem(&self, st: &mut Store, statement: &str, term: &str, origin: Origin) -> R<DocEnv> {
        let read = self.statement(st, statement)?;
        if !read.refs.is_empty() {
            return Err(referent_qed(st, &read.refs));
        }
        match self.run(st, &read, term, origin)? {
            Ok(sites) if sites.is_empty() => {}
            Ok(_) => return Err(EnvError::new("Instr_misuse", "Tut tut tut. Finish the proof before issuing instructions!")),
            Err(r) => return Err(EnvError::kernel(st, &r.error)),
        }
        self.enter_theorem(st, Checked { read })
    }

    /// A statement's explicit body (the proof-state engine's assembled term) checked against
    /// this environment in its logic (SPEC A.6): [`Checked`] if it is accepted strict;
    /// Referent_qed for a statement with referents, Instr_misuse for sites left, the checker's
    /// refusal otherwise.
    pub fn check_body(&self, st: &mut Store, read: &Read, body: aida_kernel::Body<'_>) -> R<Checked> {
        if !read.refs.is_empty() {
            return Err(referent_qed(st, &read.refs));
        }
        let sites = check_statement(st, &self.env, self.logic, read.prop, &read.refs, body, Vec::new())
            .map_err(|r| EnvError::kernel(st, &r.error))?;
        if !sites.is_empty() {
            return Err(EnvError::new("Instr_misuse", "Tut tut tut. Finish the proof before issuing instructions!"));
        }
        Ok(Checked { read: read.clone() })
    }

    /// The checked statement entered as a theorem (antitheorem: a denial).
    pub fn enter_theorem(&self, st: &mut Store, checked: Checked) -> R<DocEnv> {
        let read = checked.read;
        let mut next = self.clone();
        let (kind, done) = match read.side {
            Side::Right => (Kind::Prop, next.env.declare_axiom(st, read.name, read.prop)),
            Side::Left => (Kind::Moxia, next.env.deny(st, read.name, read.prop)),
        };
        done.map_err(|e| EnvError::kernel(st, &e))?;
        next.enter(read.name, kind, Shown::Prop(read.written));
        Ok(next)
    }

    /// The environment as the commands of a certificate (SPEC E.1), in the order the names were
    /// declared: `declare x : S.`, `declare a : (P).`, `deny d : (P).` (a replaced axiom with its
    /// last proposition, D-08).
    pub fn commands(&self, st: &Store) -> R<Vec<String>> {
        let internal = |e: Error| EnvError::new("Internal_error", format!("{e:?}"));
        self.entries
            .iter()
            .map(|e| {
                let name = st.text(e.name).map_err(internal)?;
                Ok(match (e.kind, e.shown) {
                    (_, Shown::Sort(s)) => format!("declare {name} : {}.", print::sort_command(st, s).map_err(internal)?),
                    (Kind::Moxia, Shown::Prop(p)) => format!("deny {name} : ({}).", print::prop_command(st, p).map_err(internal)?),
                    (_, Shown::Prop(p)) => format!("declare {name} : ({}).", print::prop_command(st, p).map_err(internal)?),
                })
            })
            .collect()
    }

    /// The declared names in the order they were first declared: name, kind, the sort or
    /// proposition as Fellowship prints it.
    pub fn declarations(&self, st: &Store) -> R<Vec<(String, &'static str, String)>> {
        self.declarations_from(st, 0)
    }

    /// The declarations from the `start`-th on (a name declared again keeps its place).
    pub fn declarations_from(&self, st: &Store, start: usize) -> R<Vec<(String, &'static str, String)>> {
        self.entries
            .iter()
            .skip(start)
            .map(|e| {
                let name = st.text(e.name).map_err(|err| EnvError::kernel(st, &err))?.to_owned();
                let shown = match e.shown {
                    Shown::Sort(s) => print::sort(st, s),
                    Shown::Prop(p) => print::prop(st, p),
                }
                .map_err(|err| EnvError::new("Internal_error", format!("{err:?}")))?;
                Ok((name, e.kind.word(), shown))
            })
            .collect()
    }
}
