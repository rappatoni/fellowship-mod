//! Proof states and the steps of SPEC Part B.
//!
//! A state holds the statement, the goals in order, the focus (1-based, 0 when no goal is
//! left) and the fillings of the sites: each step that changes the term records the fragment
//! it puts at the focused site, whose own sites are the goals it makes.  The term is
//! assembled from the fillings on demand ([`ProofState::body`]); a step touches the focused
//! goal only.  A step that fails returns its refusal and leaves the state as it was.

use std::collections::HashMap;
use std::sync::Arc;

use aida_elab::docenv::Read;
use aida_elab::{Arg, FCommand};
use aida_kernel::{
    alpha_eq,
    check_boolean, inst, term_sort, BinOp, Cmd, Ctx, Env, Error, FoTerm, Logic, Name, Prop, PropId, Quantifier,
    Side, Sigma, SiteKind, Sort, SortId, Store, Term, TermId,
};

use crate::list::List;

/// A refusal of a step (SPEC Part D).
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum StepError {
    /// a refusal the kernel's data names (a name clash, a sort, a leaf, ...)
    Kernel(Error),
    /// Need_args, with what is needed
    NeedArgs(&'static str),
    NoArgs,
    NoSwitch,
    /// Goal_exists false: no goal is left
    NoGoal,
    ElimCoward,
    NoElim,
    /// `axiom` at a refutation goal or `moxia` at a proof goal (D-11): the step used, the
    /// one that closes such a goal
    WrongSide(&'static str, &'static str),
}

impl From<Error> for StepError {
    fn from(e: Error) -> Self {
        StepError::Kernel(e)
    }
}

type R<T> = Result<T, StepError>;

/// A goal: its number, its mark, its side, its proposition and its sequent, newest first.
#[derive(Clone)]
pub struct Goal {
    pub meta: String,
    pub kind: SiteKind,
    pub side: Side,
    pub prop: PropId,
    pub hyps: List<(Name, PropId)>,
    pub ccls: List<(Name, PropId)>,
    pub vars: List<(Name, SortId)>,
}

fn lookup(list: &List<(Name, PropId)>, x: Name) -> Option<PropId> {
    list.iter().find(|(n, _)| *n == x).map(|e| e.1)
}

/// What a step puts at a site.
#[derive(Clone)]
enum Fill {
    Term(Term),
    Ctx(Ctx),
}

/// The fillings so far, newest first, shared between states.
#[derive(Clone, Default)]
struct Fills(Option<Arc<FillNode>>);

struct FillNode {
    site: String,
    fill: Fill,
    prev: Fills,
}

impl Drop for Fills {
    fn drop(&mut self) {
        let mut next = self.0.take();
        while let Some(node) = next {
            match Arc::try_unwrap(node) {
                Ok(mut n) => next = n.prev.0.take(),
                Err(_) => break,
            }
        }
    }
}

/// The body of a statement: a proof (theorem) or a refutation (antitheorem).
pub enum Body {
    Proof(Term),
    Refutation(Ctx),
}

/// A proof state (SPEC Part B).
#[derive(Clone)]
pub struct ProofState {
    pub statement: Read,
    pub goals: Vec<Arc<Goal>>,
    pub focus: usize,
    fills: Fills,
}

/// What a step needs besides the state: the store, the environment, the logic, a scratch
/// copy of the signature (extended by a goal's variables while a formula or a witness is
/// sorted, and restored), and the affine binder `_`.
pub struct Ambient<'a> {
    pub st: &'a mut Store,
    pub env: &'a Env,
    pub logic: Logic,
    pub sigma: &'a mut Sigma,
    pub affine: Name,
}

impl Ambient<'_> {
    /// `f` under the signature extended by the goal's variables.
    fn under_vars<T>(&mut self, g: &Goal, f: impl FnOnce(&mut Store, &mut Sigma) -> T) -> T {
        let mark = self.sigma.mark();
        let vars: Vec<(Name, SortId)> = g.vars.iter().copied().collect();
        for &(n, s) in vars.iter().rev() {
            self.sigma.push(n, s);
        }
        let r = f(self.st, self.sigma);
        self.sigma.reset(mark);
        r
    }

    /// `fresh(x)` (SPEC A.3): `_`, or none of the goal's hypotheses, conclusions and
    /// variables, nor a name of the signature.
    fn clashes(&self, g: &Goal, x: Name) -> bool {
        x != self.affine
            && (lookup(&g.hyps, x).is_some()
                || lookup(&g.ccls, x).is_some()
                || self.env.sign.contains(x)
                || g.vars.iter().any(|(n, _)| *n == x))
    }

    fn fresh(&self, g: &Goal, x: Name) -> R<()> {
        if self.clashes(g, x) {
            return Err(Error::NameClash(vec![x]).into());
        }
        Ok(())
    }

    /// `fresh₁(x)`: never `_` (amendment 7, D-15), then `fresh(x)`.
    fn fresh1(&self, g: &Goal, x: Name) -> R<()> {
        if x == self.affine {
            return Err(Error::AffineFirstOrderBinder.into());
        }
        self.fresh(g, x)
    }

    /// Δ↓: the conclusions in `lk`, none in `lj`.
    fn down(&self, ccls: &List<(Name, PropId)>) -> List<(Name, PropId)> {
        if self.logic.classical {
            ccls.clone()
        } else {
            List::new()
        }
    }

    /// `x:A` in front of a list, unless `x` is the affine binder.
    fn bind(&self, list: &List<(Name, PropId)>, x: Name, p: PropId) -> List<(Name, PropId)> {
        if x == self.affine {
            list.clone()
        } else {
            list.push((x, p))
        }
    }

    /// The sort of a quantifier one of the four quantifier rules applies to: not one over
    /// propositions, predicates or sorts (SPEC A.3; D-20).
    fn quantifier_sort(&self, names: &[Name], s: SortId) -> R<SortId> {
        let result = self.st.sort_result(s)?;
        if matches!(self.st.sort_node(result)?, Sort::Prop | Sort::Set) {
            let first = names.first().copied().ok_or(Error::Corrupt("a quantifier without names"))?;
            return Err(Error::PredicateVariable(first).into());
        }
        Ok(s)
    }

    /// A witness of sort `s` under the signature and the goal's variables.
    fn witness(&mut self, g: &Goal, u: TermId, s: SortId) -> R<()> {
        let found = self.under_vars(g, |st, sigma| term_sort(st, sigma, u))?;
        if found != s {
            return Err(Error::TypeMismatch(u, found, s).into());
        }
        Ok(())
    }

    fn instance(&mut self, p: PropId, u: TermId) -> R<PropId> {
        inst(self.st, p, u)?.ok_or_else(|| Error::Corrupt("not a quantifier").into())
    }
}

/// The goals a step makes and what it puts at the site.
struct Made {
    goals: Vec<Goal>,
    fill: Option<Fill>,
}

fn site_term(meta: &str) -> Term {
    Term::Site(SiteKind::Obligation, meta.to_owned())
}

fn site_ctx(meta: &str) -> Ctx {
    Ctx::Site(SiteKind::Obligation, meta.to_owned())
}

/// A goal made by a step at `g`: numbered `g.k`, an obligation (D-19), with its side,
/// proposition and sequent.
fn child(g: &Goal, k: usize, side: Side, prop: PropId) -> Goal {
    Goal {
        meta: format!("{}.{k}", g.meta),
        kind: SiteKind::Obligation,
        side,
        prop,
        hyps: g.hyps.clone(),
        ccls: g.ccls.clone(),
        vars: g.vars.clone(),
    }
}

fn leaf(side: Side, x: Name) -> Fill {
    match side {
        Side::Right => Fill::Term(Term::Var(x)),
        Side::Left => Fill::Ctx(Ctx::Var(x)),
    }
}

fn closed(fill: Fill) -> R<Made> {
    Ok(Made { goals: Vec::new(), fill: Some(fill) })
}

fn no_args(args: &[Arg]) -> R<()> {
    if args.is_empty() {
        Ok(())
    } else {
        Err(StepError::NoArgs)
    }
}

impl ProofState {
    /// The state of a statement just opened: one goal, `1`, with the statement's referents as
    /// its variables (in written order, as Fellowship lists them).
    pub fn open(statement: Read) -> ProofState {
        let mut vars = List::new();
        for &(n, s) in statement.refs.iter().rev() {
            vars = vars.push((n, s));
        }
        let goal = Goal {
            meta: "1".to_owned(),
            kind: SiteKind::Obligation,
            side: statement.side,
            prop: statement.prop,
            hyps: List::new(),
            ccls: List::new(),
            vars,
        };
        ProofState { statement, goals: vec![Arc::new(goal)], focus: 1, fills: Fills::default() }
    }

    /// The focused goal.
    pub fn focused(&self) -> Option<&Arc<Goal>> {
        self.focus.checked_sub(1).and_then(|i| self.goals.get(i))
    }

    /// One step (SPEC Part B's table) at the focused goal: the new state, or the refusal.
    pub fn step(&self, amb: &mut Ambient<'_>, c: &FCommand) -> R<ProofState> {
        let g = self.focused().cloned().ok_or(StepError::NoGoal)?;
        let made = match c.verb.as_str() {
            "axiom" => axiom(amb, &g, &c.args)?,
            "moxia" => moxia(amb, &g, &c.args)?,
            "cut" => cut(amb, &g, &c.args)?,
            "elim" => elim(amb, &g, &c.args)?,
            "by default" => {
                no_args(&c.args)?;
                let mut same = (*g).clone();
                same.kind = SiteKind::Delegation;
                Made { goals: vec![same], fill: None }
            }
            "idtac" => {
                no_args(&c.args)?;
                Made { goals: vec![(*g).clone()], fill: None }
            }
            _ => return Err(Error::Corrupt("not a step").into()),
        };
        Ok(self.replaced(&g, made))
    }

    /// The focused goal replaced by the goals a step made (SPEC Part B): inserted in its place
    /// with the focus on the first of them; none, and the focus stays at the same index if a
    /// goal follows, moves to goal 1 if goals remain only before it, and is 0 when none is left.
    fn replaced(&self, g: &Goal, made: Made) -> ProofState {
        let at = self.focus.saturating_sub(1);
        let n = made.goals.len();
        let mut goals = Vec::with_capacity(self.goals.len().saturating_add(n));
        goals.extend(self.goals.iter().take(at).cloned());
        goals.extend(made.goals.into_iter().map(Arc::new));
        goals.extend(self.goals.iter().skip(at.saturating_add(1)).cloned());
        let focus = if n > 0 || self.focus <= goals.len() {
            self.focus
        } else if goals.is_empty() {
            0
        } else {
            1
        };
        let focus = if goals.is_empty() { 0 } else { focus };
        let fills = match made.fill {
            Some(fill) => Fills(Some(Arc::new(FillNode { site: g.meta.clone(), fill, prev: self.fills.clone() }))),
            None => self.fills.clone(),
        };
        ProofState { statement: self.statement.clone(), goals, focus, fills }
    }

    /// The focused goal closed by the leaf `x` without any check: a deliberately wrong step,
    /// for the test that `qed` stores nothing the checker refuses (gate G5).
    #[cfg(test)]
    pub(crate) fn closed_unchecked(&self, x: Name) -> ProofState {
        match self.focused().cloned() {
            Some(g) => self.replaced(&g, Made { goals: Vec::new(), fill: Some(leaf(g.side, x)) }),
            None => self.clone(),
        }
    }

    /// The focus moved to the next (`forward`) or previous goal, wrapping around.
    pub fn switched(&self, forward: bool) -> R<ProofState> {
        let n = self.goals.len();
        match n {
            0 => Err(StepError::NoGoal),
            1 => Err(StepError::NoSwitch),
            _ => {
                let focus = if forward {
                    self.focus % n + 1
                } else if self.focus <= 1 {
                    n
                } else {
                    self.focus - 1
                };
                Ok(ProofState { focus, ..self.clone() })
            }
        }
    }

    /// The statement's body assembled from the fillings, its open sites marked as their goals.
    pub fn body(&self) -> Result<Body, Error> {
        let mut fills: HashMap<&str, &Fill> = HashMap::new();
        let mut node = self.fills.0.as_deref();
        while let Some(n) = node {
            fills.entry(n.site.as_str()).or_insert(&n.fill);
            node = n.prev.0.as_deref();
        }
        let open: HashMap<&str, SiteKind> = self.goals.iter().map(|g| (g.meta.as_str(), g.kind)).collect();
        let a = Assembler { fills, open };
        Ok(match self.statement.side {
            Side::Right => Body::Proof(a.term(&site_term("1"))?),
            Side::Left => Body::Refutation(a.ctx(&site_ctx("1"))?),
        })
    }
}

struct Assembler<'a> {
    fills: HashMap<&'a str, &'a Fill>,
    open: HashMap<&'a str, SiteKind>,
}

impl Assembler<'_> {
    fn site_kind(&self, id: &str) -> SiteKind {
        self.open.get(id).copied().unwrap_or(SiteKind::Obligation)
    }

    fn term(&self, t: &Term) -> Result<Term, Error> {
        Ok(match t {
            Term::Site(_, id) => match self.fills.get(id.as_str()) {
                Some(Fill::Term(f)) => self.term(f)?,
                Some(Fill::Ctx(_)) => return Err(Error::Corrupt("a refutation at a proof site")),
                None => Term::Site(self.site_kind(id), id.clone()),
            },
            Term::Var(x) => Term::Var(*x),
            Term::TrueIntro => Term::TrueIntro,
            Term::Mu(x, a, c) => Term::Mu(*x, *a, Box::new(self.cmd(c)?)),
            Term::Lam(x, a, b) => Term::Lam(*x, *a, Box::new(self.term(b)?)),
            Term::LamFo(x, s, b) => Term::LamFo(*x, *s, Box::new(self.term(b)?)),
            Term::Sub(e, b) => Term::Sub(Box::new(self.ctx(e)?), Box::new(self.term(b)?)),
            Term::Pair(u, b) => Term::Pair(*u, Box::new(self.term(b)?)),
        })
    }

    fn ctx(&self, e: &Ctx) -> Result<Ctx, Error> {
        Ok(match e {
            Ctx::Site(_, id) => match self.fills.get(id.as_str()) {
                Some(Fill::Ctx(f)) => self.ctx(f)?,
                Some(Fill::Term(_)) => return Err(Error::Corrupt("a proof at a refutation site")),
                None => Ctx::Site(self.site_kind(id), id.clone()),
            },
            Ctx::Var(x) => Ctx::Var(*x),
            Ctx::FalseElim => Ctx::FalseElim,
            Ctx::MuTilde(x, a, c) => Ctx::MuTilde(*x, *a, Box::new(self.cmd(c)?)),
            Ctx::Cons(t, b) => Ctx::Cons(Box::new(self.term(t)?), Box::new(self.ctx(b)?)),
            Ctx::ConsFo(u, b) => Ctx::ConsFo(*u, Box::new(self.ctx(b)?)),
            Ctx::CoLam(x, a, b) => Ctx::CoLam(*x, *a, Box::new(self.ctx(b)?)),
            Ctx::Destruct(x, s, b) => Ctx::Destruct(*x, *s, Box::new(self.ctx(b)?)),
        })
    }

    fn cmd(&self, c: &Cmd) -> Result<Cmd, Error> {
        Ok(Cmd { term: self.term(&c.term)?, formula: c.formula, ctx: self.ctx(&c.ctx)? })
    }
}

// -- the steps ---------------------------------------------------------------------------

/// `axiom`, `axiom x` (SPEC Part B; D-11, decided by the author 2026-12-09): closes a proof
/// goal (right) only, with a hypothesis or a theorem; `moxia` is its exact dual.  Named: the
/// hypothesis of that name, else the theorem (a hypothesis hides a theorem of its name, D-04).
/// Without a name: the first visible hypothesis with the goal's proposition, else the first
/// theorem with it in the byte order of names.  Propositions are compared up to the names of
/// bound variables (D-01).
fn axiom(amb: &Ambient<'_>, g: &Goal, args: &[Arg]) -> R<Made> {
    if g.side == Side::Left {
        return match args {
            [] | [Arg::Ident(_)] => Err(StepError::WrongSide("axiom", "moxia")),
            _ => Err(StepError::NeedArgs("at most one identifier")),
        };
    }
    close_with(amb, g, args, &g.hyps, &amb.env.thms)
}

/// `moxia`, `moxia x`: the exact dual of `axiom` (D-11): closes a refutation goal (left)
/// only, with a conclusion or a denial.  Named: the conclusion of that name, else the denial
/// (a conclusion hides a denial of its name, D-04).  Without a name: the first visible
/// conclusion with the goal's proposition, else the first denial with it in the byte order of
/// names, every one tried by its proposition (D-11: no longer hidden by a conclusion's name).
fn moxia(amb: &Ambient<'_>, g: &Goal, args: &[Arg]) -> R<Made> {
    if g.side == Side::Right {
        return match args {
            [] | [Arg::Ident(_)] => Err(StepError::WrongSide("moxia", "axiom")),
            _ => Err(StepError::NeedArgs("at most one identifier")),
        };
    }
    close_with(amb, g, args, &g.ccls, &amb.env.mox)
}

/// The common part of `axiom` and `moxia`: a variable of `local` (hypotheses or
/// conclusions), else an entry of `registered` (theorems or denials).
fn close_with(
    amb: &Ambient<'_>,
    g: &Goal,
    args: &[Arg],
    local: &List<(Name, PropId)>,
    registered: &HashMap<Name, PropId>,
) -> R<Made> {
    let same = |p: PropId| alpha_eq(amb.st, p, g.prop);
    match args {
        [] => {
            for (x, p) in local.iter() {
                if same(*p)? {
                    return closed(leaf(g.side, *x));
                }
            }
            let mut found: Vec<(&str, Name)> = Vec::new();
            for (n, p) in registered {
                if same(*p)? {
                    found.push((amb.st.text(*n)?, *n));
                }
            }
            found.sort_unstable();
            match found.first() {
                Some(&(_, x)) => closed(leaf(g.side, x)),
                None => Err(Error::NotTrivial.into()),
            }
        }
        [Arg::Ident(x)] => {
            if *x == amb.affine && amb.env.sign.contains(amb.affine) {
                return Err(Error::AffineInContextBug.into()); // `_` in Σ: unreachable since D-06
            }
            match lookup(local, *x).or_else(|| registered.get(x).copied()) {
                None => Err(Error::HypCclMatch(*x).into()),
                Some(p) if same(p)? => closed(leaf(g.side, *x)),
                Some(_) => Err(Error::NotTrivial.into()),
            }
        }
        _ => Err(StepError::NeedArgs("at most one identifier")),
    }
}

/// `cut (P) x`.
fn cut(amb: &mut Ambient<'_>, g: &Goal, args: &[Arg]) -> R<Made> {
    let [Arg::Formula(p), Arg::Ident(x)] = args else {
        return Err(StepError::NeedArgs("a proposition"));
    };
    let (p, x) = (*p, *x);
    if x == amb.affine && amb.env.sign.contains(amb.affine) {
        return Err(Error::AffineInContextBug.into()); // D-06
    }
    amb.fresh(g, x)?;
    amb.under_vars(g, |st, sigma| check_boolean(st, sigma, p))?;
    let (m1, m2) = (format!("{}.1", g.meta), format!("{}.2", g.meta));
    let cmd = Cmd { term: site_term(&m1), formula: p, ctx: site_ctx(&m2) };
    let (mut first, mut second) = (child(g, 1, Side::Right, p), child(g, 2, Side::Left, p));
    let fill = match g.side {
        Side::Right => {
            let with_x = amb.bind(&g.ccls, x, g.prop);
            first.ccls = amb.down(&with_x);
            second.ccls = with_x;
            Fill::Term(Term::Mu(x, g.prop, Box::new(cmd)))
        }
        Side::Left => {
            let hyps = amb.bind(&g.hyps, x, g.prop);
            first.hyps = hyps.clone();
            first.ccls = amb.down(&g.ccls);
            second.hyps = hyps;
            Fill::Ctx(Ctx::MuTilde(x, g.prop, Box::new(cmd)))
        }
    };
    Ok(Made { goals: vec![first, second], fill: Some(fill) })
}

/// The one name a step needs (Need_args "an identifier" without one).
fn one_name(args: &[Arg]) -> R<Name> {
    match args {
        [Arg::Ident(x)] => Ok(*x),
        _ => Err(StepError::NeedArgs("an identifier")),
    }
}

/// `elim`, by the side and the shape of the focused goal's proposition.
fn elim(amb: &mut Ambient<'_>, g: &Goal, args: &[Arg]) -> R<Made> {
    let node = amb.st.prop_node(g.prop)?.clone();
    let meta1 = format!("{}.1", g.meta);
    match (g.side, node) {
        (Side::Right, Prop::Bin(BinOp::Imp, a, b)) => {
            let x = one_name(args)?;
            amb.fresh(g, x)?;
            let mut m1 = child(g, 1, Side::Right, b);
            m1.hyps = amb.bind(&g.hyps, x, a);
            Ok(Made { goals: vec![m1], fill: Some(Fill::Term(Term::Lam(x, a, Box::new(site_term(&meta1))))) })
        }
        (Side::Left, Prop::Bin(BinOp::Imp, a, b)) => {
            let mut m1 = child(g, 1, Side::Right, a);
            m1.ccls = amb.down(&g.ccls);
            let m2 = child(g, 2, Side::Left, b);
            let fill = Ctx::Cons(Box::new(site_term(&m1.meta)), Box::new(site_ctx(&m2.meta)));
            Ok(Made { goals: vec![m1, m2], fill: Some(Fill::Ctx(fill)) })
        }
        (Side::Right, Prop::Bin(BinOp::Minus, a, b)) => {
            let m1 = child(g, 1, Side::Left, b);
            let m2 = child(g, 2, Side::Right, a);
            let fill = Term::Sub(Box::new(site_ctx(&m1.meta)), Box::new(site_term(&m2.meta)));
            Ok(Made { goals: vec![m1, m2], fill: Some(Fill::Term(fill)) })
        }
        (Side::Left, Prop::Bin(BinOp::Minus, a, b)) => {
            let x = one_name(args)?;
            amb.fresh(g, x)?;
            let mut m1 = child(g, 1, Side::Left, a);
            m1.ccls = amb.bind(&amb.down(&g.ccls), x, b);
            Ok(Made { goals: vec![m1], fill: Some(Fill::Ctx(Ctx::CoLam(x, b, Box::new(site_ctx(&meta1))))) })
        }
        (side @ (Side::Right | Side::Left), Prop::Quant(q, names, s, body))
            if (side == Side::Right) == (q == Quantifier::Forall) =>
        {
            // forall on the right, exists on the left: binders
            let s = amb.quantifier_sort(&names, s)?;
            match args {
                [] => {
                    if names.contains(&amb.affine) {
                        return Err(Error::AffineFirstOrderBinder.into());
                    }
                    // a name clashes with the context, or with another of the names bound at once
                    let twice = |n: Name| names.iter().filter(|&&m| m == n).count() > 1;
                    let clashing: Vec<Name> =
                        names.iter().copied().filter(|&n| amb.clashes(g, n) || twice(n)).collect();
                    if !clashing.is_empty() {
                        return Err(Error::NameClash(clashing).into());
                    }
                    let mut m1 = child(g, 1, side, body);
                    for &n in names.iter().rev() {
                        m1.vars = m1.vars.push((n, s));
                    }
                    let fill = match side {
                        Side::Right => {
                            let mut t = site_term(&meta1);
                            for &n in names.iter().rev() {
                                t = Term::LamFo(n, s, Box::new(t));
                            }
                            Fill::Term(t)
                        }
                        Side::Left => {
                            let mut e = site_ctx(&meta1);
                            for &n in names.iter().rev() {
                                e = Ctx::Destruct(n, s, Box::new(e));
                            }
                            Fill::Ctx(e)
                        }
                    };
                    Ok(Made { goals: vec![m1], fill: Some(fill) })
                }
                [Arg::Ident(x)] => {
                    let x = *x;
                    amb.fresh1(g, x)?;
                    let var = amb.st.term(FoTerm::Sym(x))?;
                    let prop = amb.instance(g.prop, var)?;
                    let mut m1 = child(g, 1, side, prop);
                    m1.vars = g.vars.push((x, s));
                    let fill = match side {
                        Side::Right => Fill::Term(Term::LamFo(x, s, Box::new(site_term(&meta1)))),
                        Side::Left => Fill::Ctx(Ctx::Destruct(x, s, Box::new(site_ctx(&meta1)))),
                    };
                    Ok(Made { goals: vec![m1], fill: Some(fill) })
                }
                _ => Err(StepError::NeedArgs("at most one identifier")),
            }
        }
        (side, Prop::Quant(_, names, s, _)) => {
            // forall on the left, exists on the right: a witness
            let s = amb.quantifier_sort(&names, s)?;
            let [Arg::Expression(u)] = args else {
                return Err(StepError::NeedArgs("a term"));
            };
            let u = *u;
            amb.witness(g, u, s)?;
            let prop = amb.instance(g.prop, u)?;
            let m1 = child(g, 1, side, prop);
            let fill = match side {
                Side::Left => Fill::Ctx(Ctx::ConsFo(u, Box::new(site_ctx(&meta1)))),
                Side::Right => Fill::Term(Term::Pair(u, Box::new(site_term(&meta1)))),
            };
            Ok(Made { goals: vec![m1], fill: Some(fill) })
        }
        (Side::Right, Prop::True) => closed(Fill::Term(Term::TrueIntro)),
        (Side::Left, Prop::False) => {
            if amb.logic.minimal {
                return Err(Error::MinimalUndef.into());
            }
            closed(Fill::Ctx(Ctx::FalseElim))
        }
        (Side::Left, Prop::True) | (Side::Right, Prop::False) => Err(StepError::ElimCoward),
        (_, Prop::Sym(_) | Prop::App(..)) => Err(StepError::NoElim),
        // conjunction, disjunction, negation: no steps in the kernel (D-09)
        (_, Prop::Bin(BinOp::And | BinOp::Or, ..) | Prop::Neg(_)) => Err(Error::OutsideFragment.into()),
    }
}
