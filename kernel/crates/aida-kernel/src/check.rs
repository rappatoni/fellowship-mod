//! The checker (SPEC A.3-A.6): an explicit term against a proposition, in
//! an environment and a logic.  It accepts and lists the open sites with
//! their sequents, or refuses with a code and the path of the subterm.
//!
//! Paths: the child numbers from the root, children (proofs and
//! refutations) numbered in printing order: `μ`, `μ'` and `t*e`: 1 the
//! proof, 2 the refutation; `e*t`: 1 the refutation, 2 the proof; every
//! other constructor has its one child as 1.

use std::collections::HashMap;

use crate::alpha::alpha_eq;
use crate::env::Env;
use crate::error::Error;
use crate::infer::{check_boolean, term_sort, Sigma};
use crate::store::{BinOp, FoTerm, Name, Prop, PropId, Quantifier, Sort, SortId, Store, TermId};
use crate::subst::inst;
use crate::term::{Ctx, SiteKind, Term};

/// `lk` (classical) or `lj`; minimal or not (SPEC A.2).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct Logic {
    pub classical: bool,
    pub minimal: bool,
}

/// Prove the proposition (right) or refute it (left).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Side {
    Right,
    Left,
}

/// An open site with its sequent: hypotheses, conclusions and variables
/// newest first, as Fellowship lists them.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Site {
    pub id: String,
    pub kind: SiteKind,
    pub side: Side,
    pub hyps: Vec<(Name, PropId)>,
    pub ccls: Vec<(Name, PropId)>,
    pub vars: Vec<(Name, SortId)>,
    pub prop: PropId,
}

/// A refusal: its code (SPEC Part D) and where.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Refusal {
    pub error: Error,
    pub path: Vec<u32>,
}

/// Hypotheses or conclusions, newest last; entries below `floor` are not
/// visible (conclusions dropped by `lj`, Δ↓).
#[derive(Default)]
struct Scope {
    entries: Vec<(Name, PropId)>,
    index: HashMap<Name, Vec<usize>>,
    floor: usize,
}

impl Scope {
    fn push(&mut self, n: Name, p: PropId) {
        self.index.entry(n).or_default().push(self.entries.len());
        self.entries.push((n, p));
    }

    fn pop(&mut self) {
        if let Some((n, _)) = self.entries.pop() {
            if let Some(v) = self.index.get_mut(&n) {
                v.pop();
            }
        }
    }

    /// The newest visible entry of that name.
    fn lookup(&self, n: Name) -> Option<PropId> {
        let i = *self.index.get(&n)?.last()?;
        if i < self.floor {
            return None;
        }
        self.entries.get(i).map(|e| e.1)
    }

    fn visible(&self) -> Vec<(Name, PropId)> {
        self.entries.get(self.floor..).unwrap_or(&[]).iter().rev().copied().collect()
    }
}

struct Checker<'a> {
    st: &'a mut Store,
    env: &'a Env,
    logic: Logic,
    hyps: Scope,
    ccls: Scope,
    /// `sign` extended by Ξ
    sigma: Sigma,
    xi: Vec<(Name, SortId)>,
    affine: Name,
    sites: Vec<Site>,
    path: Vec<u32>,
}

impl Checker<'_> {
    fn fail<T>(&self, error: Error) -> Result<T, Refusal> {
        Err(Refusal { error, path: self.path.clone() })
    }

    fn lift<T>(&self, r: Result<T, Error>) -> Result<T, Refusal> {
        r.map_err(|error| Refusal { error, path: self.path.clone() })
    }

    fn child<T>(&mut self, k: u32, f: impl FnOnce(&mut Self) -> Result<T, Refusal>) -> Result<T, Refusal> {
        self.path.push(k);
        let r = f(self);
        self.path.pop();
        r
    }

    /// `fresh(x)`: `_`, or not a visible hypothesis or conclusion, nor in
    /// `sign` or Ξ (SPEC A.3).
    fn fresh(&self, x: Name) -> Result<(), Refusal> {
        if x != self.affine
            && (self.hyps.lookup(x).is_some() || self.ccls.lookup(x).is_some() || self.sigma.contains(x))
        {
            return self.fail(Error::NameClash(vec![x]));
        }
        Ok(())
    }

    /// `fresh₁(x)`: never `_` (amendment 7), then `fresh(x)`.
    fn fresh1(&self, x: Name) -> Result<(), Refusal> {
        if x == self.affine {
            return self.fail(Error::AffineFirstOrderBinder);
        }
        self.fresh(x)
    }

    /// The binder of a cut: `_` in `sign` is Fellowship's internal bug
    /// (`tactics.ml:327`, D-06), then `fresh(x)`.
    fn cut_binder(&self, x: Name) -> Result<(), Refusal> {
        if x == self.affine && self.sigma.contains(x) {
            return self.fail(Error::AffineInContextBug);
        }
        self.fresh(x)
    }

    fn annotation(&self, given: PropId, expected: PropId) -> Result<(), Refusal> {
        if self.lift(alpha_eq(self.st, given, expected))? {
            Ok(())
        } else {
            self.fail(Error::AnnotationMismatch)
        }
    }

    fn bin(&self, a: PropId, op: BinOp) -> Result<(PropId, PropId), Refusal> {
        match self.lift(self.st.prop_node(a))? {
            Prop::Bin(o, l, r) if *o == op => Ok((*l, *r)),
            _ => self.fail(Error::ConstructorMismatch),
        }
    }

    /// The sort of the quantifier `a` must be for one of the four quantifier rules.  A
    /// quantifier over propositions, predicates or sorts (its sort's result is `bool`, or it is
    /// `type`) takes none of them (SPEC A.3; DIVERGENCES D-20).
    fn quant(&self, a: PropId, q: Quantifier) -> Result<SortId, Refusal> {
        let (first, s) = match self.lift(self.st.prop_node(a))? {
            Prop::Quant(k, names, s, _) if *k == q => (names.first().copied(), *s),
            _ => return self.fail(Error::ConstructorMismatch),
        };
        let result = self.lift(self.st.sort_result(s))?;
        if matches!(self.lift(self.st.sort_node(result))?, Sort::Prop | Sort::Set) {
            let Some(n) = first else {
                return self.fail(Error::Corrupt("a quantifier without names"));
            };
            return self.fail(Error::PredicateVariable(n));
        }
        Ok(s)
    }

    fn instance(&mut self, a: PropId, u: TermId) -> Result<PropId, Refusal> {
        match inst(self.st, a, u) {
            Ok(Some(p)) => Ok(p),
            Ok(None) => self.fail(Error::ConstructorMismatch),
            Err(e) => self.fail(e),
        }
    }

    /// A witness: its sort under `sign` and Ξ must be `s`.
    fn witness(&mut self, u: TermId, s: SortId) -> Result<(), Refusal> {
        let found = term_sort(self.st, &self.sigma, u);
        let found = self.lift(found)?;
        if found == s {
            Ok(())
        } else {
            self.fail(Error::TypeMismatch(u, found, s))
        }
    }

    fn with_var<T>(
        &mut self,
        x: Name,
        s: SortId,
        f: impl FnOnce(&mut Self) -> Result<T, Refusal>,
    ) -> Result<T, Refusal> {
        let mark = self.sigma.mark();
        self.sigma.push(x, s);
        self.xi.push((x, s));
        let r = f(self);
        self.xi.pop();
        self.sigma.reset(mark);
        r
    }

    fn with_hyp<T>(
        &mut self,
        x: Name,
        p: PropId,
        f: impl FnOnce(&mut Self) -> Result<T, Refusal>,
    ) -> Result<T, Refusal> {
        if x == self.affine {
            return f(self);
        }
        self.hyps.push(x, p);
        let r = f(self);
        self.hyps.pop();
        r
    }

    fn with_ccl<T>(
        &mut self,
        x: Name,
        p: PropId,
        f: impl FnOnce(&mut Self) -> Result<T, Refusal>,
    ) -> Result<T, Refusal> {
        if x == self.affine {
            return f(self);
        }
        self.ccls.push(x, p);
        let r = f(self);
        self.ccls.pop();
        r
    }

    /// Δ↓: in `lj` the conclusions so far are not visible inside `f`.
    fn dropped<T>(&mut self, f: impl FnOnce(&mut Self) -> Result<T, Refusal>) -> Result<T, Refusal> {
        if self.logic.classical {
            return f(self);
        }
        let floor = self.ccls.floor;
        self.ccls.floor = self.ccls.entries.len();
        let r = f(self);
        self.ccls.floor = floor;
        r
    }

    fn site(&mut self, kind: SiteKind, id: &str, side: Side, prop: PropId) {
        let vars = self.xi.iter().rev().copied().collect();
        let site =
            Site { id: id.to_owned(), kind, side, hyps: self.hyps.visible(), ccls: self.ccls.visible(), vars, prop };
        self.sites.push(site);
    }

    fn formula(&mut self, p: PropId) -> Result<(), Refusal> {
        let r = check_boolean(self.st, &mut self.sigma, p);
        self.lift(r)
    }

    /// `x` against `a`, found in `found` (SPEC A.4, A.5, row `x`).
    fn leaf(&self, x: Name, found: Option<PropId>, a: PropId) -> Result<(), Refusal> {
        match found {
            None => self.fail(Error::HypCclMatch(x)),
            // the same proposition up to the names of bound variables (D-01, plan item 37)
            Some(p) if self.lift(alpha_eq(self.st, p, a))? => Ok(()),
            Some(_) => self.fail(Error::NotTrivial),
        }
    }

    /// `t` proves `a` (SPEC A.4).
    fn term(&mut self, t: &Term, a: PropId) -> Result<(), Refusal> {
        match t {
            Term::Var(x) => {
                if *x == self.affine && self.sigma.contains(*x) {
                    return self.fail(Error::AffineInContextBug);
                }
                let found = self.hyps.lookup(*x).or_else(|| self.env.thms.get(x).copied());
                self.leaf(*x, found, a)
            }
            Term::Mu(x, given, cmd) => {
                self.annotation(*given, a)?;
                self.cut_binder(*x)?;
                self.formula(cmd.formula)?;
                let (x, p) = (*x, cmd.formula);
                if self.logic.classical {
                    self.child(1, |c| c.with_ccl(x, a, |c| c.term(&cmd.term, p)))?;
                } else {
                    self.child(1, |c| c.dropped(|c| c.term(&cmd.term, p)))?;
                }
                self.child(2, |c| c.with_ccl(x, a, |c| c.ctx(&cmd.ctx, p)))
            }
            Term::Lam(x, given, body) => {
                let (a1, a2) = self.bin(a, BinOp::Imp)?;
                self.annotation(*given, a1)?;
                self.fresh(*x)?;
                let x = *x;
                self.child(1, |c| c.with_hyp(x, a1, |c| c.term(body, a2)))
            }
            Term::Sub(e, t) => {
                let (a1, a2) = self.bin(a, BinOp::Minus)?;
                self.child(1, |c| c.ctx(e, a2))?;
                self.child(2, |c| c.term(t, a1))
            }
            Term::LamFo(x, s, body) => {
                let sort = self.quant(a, Quantifier::Forall)?;
                self.fresh1(*x)?;
                if *s != sort {
                    return self.fail(Error::AnnotationMismatch);
                }
                let var = self.st.term(FoTerm::Sym(*x));
                let var = self.lift(var)?;
                let b = self.instance(a, var)?;
                let x = *x;
                self.child(1, |c| c.with_var(x, sort, |c| c.term(body, b)))
            }
            Term::Pair(u, t) => {
                let sort = self.quant(a, Quantifier::Exists)?;
                self.witness(*u, sort)?;
                let b = self.instance(a, *u)?;
                self.child(1, |c| c.term(t, b))
            }
            Term::TrueIntro => match self.lift(self.st.prop_node(a))? {
                Prop::True => Ok(()),
                _ => self.fail(Error::ConstructorMismatch),
            },
            Term::Site(kind, id) => {
                self.site(*kind, id, Side::Right, a);
                Ok(())
            }
        }
    }

    /// `e` refutes `a` (SPEC A.5).
    fn ctx(&mut self, e: &Ctx, a: PropId) -> Result<(), Refusal> {
        match e {
            Ctx::Var(x) => {
                // as moxia: a conclusion, else a denial (axiom on the left is the
                // same without denials; its check of `_` is not made here, D-06)
                let found = self.ccls.lookup(*x).or_else(|| self.env.mox.get(x).copied());
                self.leaf(*x, found, a)
            }
            Ctx::MuTilde(x, given, cmd) => {
                self.annotation(*given, a)?;
                self.cut_binder(*x)?;
                self.formula(cmd.formula)?;
                let (x, p) = (*x, cmd.formula);
                self.with_hyp(x, a, |c| {
                    c.child(1, |c| c.dropped(|c| c.term(&cmd.term, p)))?;
                    c.child(2, |c| c.ctx(&cmd.ctx, p))
                })
            }
            Ctx::Cons(t, e) => {
                let (a1, a2) = self.bin(a, BinOp::Imp)?;
                self.child(1, |c| c.dropped(|c| c.term(t, a1)))?;
                self.child(2, |c| c.ctx(e, a2))
            }
            Ctx::ConsFo(u, e) => {
                let sort = self.quant(a, Quantifier::Forall)?;
                self.witness(*u, sort)?;
                let b = self.instance(a, *u)?;
                self.child(1, |c| c.ctx(e, b))
            }
            Ctx::CoLam(x, given, body) => {
                let (a1, a2) = self.bin(a, BinOp::Minus)?;
                self.annotation(*given, a2)?;
                self.fresh(*x)?;
                let x = *x;
                self.child(1, |c| c.dropped(|c| c.with_ccl(x, a2, |c| c.ctx(body, a1))))
            }
            Ctx::Destruct(x, s, body) => {
                let sort = self.quant(a, Quantifier::Exists)?;
                self.fresh1(*x)?;
                if *s != sort {
                    return self.fail(Error::AnnotationMismatch);
                }
                let var = self.st.term(FoTerm::Sym(*x));
                let var = self.lift(var)?;
                let b = self.instance(a, var)?;
                let x = *x;
                self.child(1, |c| c.with_var(x, sort, |c| c.ctx(body, b)))
            }
            Ctx::FalseElim => match self.lift(self.st.prop_node(a))? {
                Prop::False if self.logic.minimal => self.fail(Error::MinimalUndef),
                Prop::False => Ok(()),
                _ => self.fail(Error::ConstructorMismatch),
            },
            Ctx::Site(kind, id) => {
                self.site(*kind, id, Side::Left, a);
                Ok(())
            }
        }
    }
}

/// What a statement's body is checked as.
pub enum Body<'t> {
    /// a theorem: the term proves the statement
    Proof(&'t Term),
    /// an antitheorem: the context refutes it
    Refutation(&'t Ctx),
}

/// Checks a statement's body (SPEC A.6): `prop` (of sort `bool` under
/// `sign` and `refs`, checked here) proved or refuted with Γ and Δ empty
/// and Ξ = `refs`.  `root` is the path of the body in the printed term
/// (`[1]` under Fellowship's root wrapper).  The open sites in printing
/// order, or the refusal.
pub fn check_statement(
    st: &mut Store,
    env: &Env,
    logic: Logic,
    prop: PropId,
    refs: &[(Name, SortId)],
    body: Body<'_>,
    root: Vec<u32>,
) -> Result<Vec<Site>, Refusal> {
    let affine = st.name("_").map_err(|error| Refusal { error, path: Vec::new() })?;
    let mut c = Checker {
        st,
        env,
        logic,
        hyps: Scope::default(),
        ccls: Scope::default(),
        sigma: env.sign.clone(),
        xi: Vec::new(),
        affine,
        sites: Vec::new(),
        path: root,
    };
    for &(n, s) in refs {
        c.sigma.push(n, s);
        c.xi.push((n, s));
    }
    c.formula(prop)?;
    match body {
        Body::Proof(t) => c.term(t, prop)?,
        Body::Refutation(e) => c.ctx(e, prop)?,
    }
    Ok(c.sites)
}
