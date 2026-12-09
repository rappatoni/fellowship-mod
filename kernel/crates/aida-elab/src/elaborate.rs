//! Resolve the reader's overloaded constructors and omitted command formulas (SPEC F).
use aida_kernel::{
    alpha_eq, check_statement, inst, BinOp, Body, Cmd, Ctx, Env, Error, FoTerm, Logic, Name, Prop, PropId, Quantifier,
    Refusal, Side, Sigma, Site, SiteKind, Sort, SortId, Store, Term,
};

use crate::derived::eliminate_negation;
use crate::root::{proof_wrapper, refutation_wrapper, Origin};
use crate::syntax::{Annot, Command, Ctx as E, ProofTerm, Term as T};

type R<T> = Result<T, Error>;

/// The checked statement and its proof or refutation use the same store as the environment.
pub struct Statement<'a> {
    pub env: &'a Env,
    pub logic: Logic,
    pub side: Side,
    pub prop: PropId,
    pub refs: &'a [(Name, SortId)],
}

#[derive(Clone, Copy, Default)]
struct Scope {
    drop_ccls: bool,
    hyp: Option<(Name, PropId)>,
    ccl: Option<(Name, PropId)>,
    var: Option<(Name, SortId)>,
}

struct Reader<'a> {
    st: &'a mut Store,
    env: &'a Env,
    logic: Logic,
    sigma: Sigma,
    hyps: Vec<(Name, PropId)>,
    ccls: Vec<(Name, PropId)>,
    floor: usize,
    affine: Name,
    path: Vec<u32>,
    // Record the innermost failed node before its scope is unwound.
    failed: Option<Vec<u32>>,
}

impl Reader<'_> {
    fn scoped<A>(&mut self, scope: Scope, f: impl FnOnce(&mut Self) -> R<A>) -> R<A> {
        let (h, d, mark, floor) = (self.hyps.len(), self.ccls.len(), self.sigma.mark(), self.floor);
        if scope.drop_ccls && !self.logic.classical {
            self.floor = d;
        }
        if let Some(pair) = scope.hyp.filter(|(n, _)| *n != self.affine) {
            self.hyps.push(pair);
        }
        if let Some(pair) = scope.ccl.filter(|(n, _)| *n != self.affine) {
            self.ccls.push(pair);
        }
        if let Some((n, s)) = scope.var {
            self.sigma.push(n, s);
        }
        let r = f(self);
        self.hyps.truncate(h);
        self.ccls.truncate(d);
        self.sigma.reset(mark);
        self.floor = floor;
        r
    }

    fn child<A>(&mut self, index: u32, scope: Scope, f: impl FnOnce(&mut Self) -> R<A>) -> R<A> {
        self.path.push(index);
        let result = self.scoped(scope, f);
        if result.is_err() && self.failed.is_none() {
            self.failed = Some(self.path.clone());
        }
        self.path.pop();
        result
    }

    fn normalized(&mut self, p: PropId) -> R<PropId> {
        eliminate_negation(self.st, p)
    }

    fn lookup(&self, n: Name, side: Side) -> Option<PropId> {
        let (locals, globals) = match side {
            Side::Right => (self.hyps.as_slice(), &self.env.thms),
            Side::Left => (self.ccls.get(self.floor..).unwrap_or_default(), &self.env.mox),
        };
        locals.iter().rev().find(|(k, _)| *k == n).map(|p| p.1).or_else(|| globals.get(&n).copied())
    }

    fn connective(&self, p: PropId, op: BinOp) -> R<(PropId, PropId)> {
        match self.st.prop_node(p)? {
            Prop::Bin(o, a, b) if *o == op => Ok((*a, *b)),
            _ => Err(Error::ConstructorMismatch),
        }
    }

    fn instance(&mut self, p: PropId, u: aida_kernel::TermId) -> R<PropId> {
        inst(self.st, p, u)?.ok_or(Error::ConstructorMismatch)
    }

    fn binder_sort(&mut self, a: &Annot) -> R<SortId> {
        match a {
            Annot::Sort(s) => Ok(*s),
            Annot::Prop(p) => self.prop_as_sort(*p)?.ok_or(Error::AnnotationMismatch),
        }
    }

    fn prop_as_sort(&mut self, p: PropId) -> R<Option<SortId>> {
        let sort = match self.st.prop_node(p)?.clone() {
            Prop::Sym(n) => Sort::Sym(n),
            Prop::Bin(BinOp::Imp, a, b) => match (self.prop_as_sort(a)?, self.prop_as_sort(b)?) {
                (Some(a), Some(b)) => Sort::Arr(a, b),
                _ => return Ok(None),
            },
            _ => return Ok(None),
        };
        self.st.sort(sort).map(Some)
    }

    /// F.2: resolve a lambda without an expected proposition by A.7's sort-name test.
    fn synthetic_sort(&mut self, a: &Annot) -> R<Option<SortId>> {
        if let Annot::Sort(s) = a {
            return Ok(Some(*s));
        }
        let Annot::Prop(p) = a else { return Ok(None) };
        let Some(s) = self.prop_as_sort(*p)? else { return Ok(None) };
        // a sort's names are declared of sort `type` (D-05)
        let set = self.st.sort(Sort::Set)?;
        Ok(self
            .st
            .sort_symbols(s)?
            .into_iter()
            .all(|n| self.env.sign.get(n) == Some(set))
            .then_some(s))
    }

    fn synth_term(&mut self, t: &T) -> R<Option<PropId>> {
        match t {
            T::Leaf(n) => Ok(self.lookup(*n, Side::Right)),
            T::Mu(_, a, _) => self.normalized(*a).map(Some),
            T::Lambda(n, a, body) => {
                if let Some(s) = self.synthetic_sort(a)? {
                    let scope = Scope { var: Some((*n, s)), ..Scope::default() };
                    let b = self.scoped(scope, |r| r.synth_term(body))?;
                    b.map(|b| self.st.prop(Prop::Quant(Quantifier::Forall, vec![*n], s, b))).transpose()
                } else if let Annot::Prop(p) = a {
                    let p = self.normalized(*p)?;
                    let scope = Scope { hyp: Some((*n, p)), ..Scope::default() };
                    let b = self.scoped(scope, |r| r.synth_term(body))?;
                    b.map(|b| self.st.prop(Prop::Bin(BinOp::Imp, p, b))).transpose()
                } else {
                    Ok(None)
                }
            }
            T::Sonc(e, t) => match (self.synth_ctx(e)?, self.synth_term(t)?) {
                (Some(b), Some(a)) => self.st.prop(Prop::Bin(BinOp::Minus, a, b)).map(Some),
                _ => Ok(None),
            },
            T::TrueIntro => self.st.truth().map(Some),
            T::Goal(_) | T::Deleg(_) | T::Pair(..) => Ok(None),
        }
    }

    fn synth_ctx(&mut self, e: &E) -> R<Option<PropId>> {
        match e {
            E::Leaf(n) => Ok(self.lookup(*n, Side::Left)),
            E::MuTilde(_, a, _) => self.normalized(*a).map(Some),
            E::Cons(t, e) => {
                if matches!(t.as_ref(), T::Leaf(n) if self.sigma.contains(*n)) {
                    return Ok(None);
                }
                let a = self.scoped(Scope { drop_ccls: true, ..Scope::default() }, |r| r.synth_term(t))?;
                match (a, self.synth_ctx(e)?) {
                    (Some(a), Some(b)) => self.st.prop(Prop::Bin(BinOp::Imp, a, b)).map(Some),
                    _ => Ok(None),
                }
            }
            E::CoLambda(n, b, e) => {
                let b = self.normalized(*b)?;
                let a =
                    self.scoped(Scope { drop_ccls: true, ccl: Some((*n, b)), ..Scope::default() }, |r| r.synth_ctx(e))?;
                a.map(|a| self.st.prop(Prop::Bin(BinOp::Minus, a, b))).transpose()
            }
            E::Destruct(n, s, e) => {
                let b = self.scoped(Scope { var: Some((*n, *s)), ..Scope::default() }, |r| r.synth_ctx(e))?;
                b.map(|b| self.st.prop(Prop::Quant(Quantifier::Exists, vec![*n], *s, b))).transpose()
            }
            E::FalseElim => self.st.falsity().map(Some),
            E::Laog(_) | E::Geled(_) | E::ConsFo(..) => Ok(None),
        }
    }

    fn command(&mut self, c: &Command, proof: Scope, ctx: Scope) -> R<Box<Cmd>> {
        let formula = if let Some(p) = c.formula {
            self.normalized(p)?
        } else {
            let mut forced = None;
            if let T::Leaf(n) = c.term {
                forced = self.scoped(proof, |r| Ok(r.lookup(n, Side::Right)))?;
            }
            if forced.is_none() {
                if let E::Leaf(n) = c.ctx {
                    forced = self.scoped(ctx, |r| Ok(r.lookup(n, Side::Left)))?;
                }
            }
            if forced.is_none() {
                forced = self.scoped(proof, |r| r.synth_term(&c.term))?;
            }
            if forced.is_none() {
                forced = self.scoped(ctx, |r| r.synth_ctx(&c.ctx))?;
            }
            forced.ok_or(Error::CutFormulaUnknown)?
        };
        let term = self.child(1, proof, |r| r.term(&c.term, formula))?;
        let ctx = self.child(2, ctx, |r| r.ctx(&c.ctx, formula))?;
        Ok(Box::new(Cmd { term, formula, ctx }))
    }

    fn term(&mut self, t: &T, p: PropId) -> R<Term> {
        let same = Scope::default();
        Ok(match t {
            T::Leaf(n) => Term::Var(*n),
            T::Goal(id) => Term::Site(SiteKind::Obligation, id.clone()),
            T::Deleg(id) => Term::Site(SiteKind::Delegation, id.clone()),
            T::TrueIntro => Term::TrueIntro,
            T::Mu(n, a, c) => {
                let a = self.normalized(*a)?;
                let bind = Scope { ccl: Some((*n, p)), ..same };
                let proof = if self.logic.classical { bind } else { Scope { drop_ccls: true, ..same } };
                Term::Mu(*n, a, self.command(c, proof, bind)?)
            }
            T::Lambda(n, a, t) => match self.st.prop_node(p)?.clone() {
                Prop::Quant(Quantifier::Forall, _, s, _) => {
                    let given = self.binder_sort(a)?;
                    let u = self.st.term(FoTerm::Sym(*n))?;
                    let b = self.instance(p, u)?;
                    let t = self.child(1, Scope { var: Some((*n, s)), ..same }, |r| r.term(t, b))?;
                    Term::LamFo(*n, given, Box::new(t))
                }
                Prop::Bin(BinOp::Imp, l, b) => {
                    let Annot::Prop(a) = a else { return Err(Error::AnnotationMismatch) };
                    let given = self.normalized(*a)?;
                    let t = self.child(1, Scope { hyp: Some((*n, l)), ..same }, |r| r.term(t, b))?;
                    Term::Lam(*n, given, Box::new(t))
                }
                _ => return Err(Error::ConstructorMismatch),
            },
            T::Sonc(e, t) => {
                let (a, b) = self.connective(p, BinOp::Minus)?;
                let e = self.child(1, same, |r| r.ctx(e, b))?;
                let t = self.child(2, same, |r| r.term(t, a))?;
                Term::Sub(Box::new(e), Box::new(t))
            }
            T::Pair(u, t) => {
                if matches!(self.st.prop_node(p)?, Prop::Bin(BinOp::And, ..)) {
                    return Err(Error::OutsideFragment);
                }
                if !matches!(self.st.prop_node(p)?, Prop::Quant(Quantifier::Exists, ..)) {
                    return Err(Error::ConstructorMismatch);
                }
                let b = self.instance(p, *u)?;
                Term::Pair(*u, Box::new(self.child(1, same, |r| r.term(t, b))?))
            }
        })
    }

    fn ctx(&mut self, e: &E, p: PropId) -> R<Ctx> {
        let same = Scope::default();
        Ok(match e {
            E::Leaf(n) => Ctx::Var(*n),
            E::Laog(id) => Ctx::Site(SiteKind::Obligation, id.clone()),
            E::Geled(id) => Ctx::Site(SiteKind::Delegation, id.clone()),
            E::FalseElim => Ctx::FalseElim,
            E::MuTilde(n, a, c) => {
                let a = self.normalized(*a)?;
                let bind = Scope { hyp: Some((*n, p)), ..same };
                Ctx::MuTilde(*n, a, self.command(c, Scope { drop_ccls: true, ..bind }, bind)?)
            }
            E::ConsFo(u, e) if matches!(self.st.prop_node(p)?, Prop::Bin(BinOp::Imp, ..)) => {
                let (a, b) = self.connective(p, BinOp::Imp)?;
                let site = crate::syntax::labelled_site(self.st, *u)?.ok_or(Error::ConstructorMismatch)?;
                let t = self.child(1, Scope { drop_ccls: true, ..same }, |r| r.term(&site, a))?;
                let e = self.child(2, same, |r| r.ctx(e, b))?;
                Ctx::Cons(Box::new(t), Box::new(e))
            }
            E::Cons(t, e) if matches!(self.st.prop_node(p)?, Prop::Bin(BinOp::Imp, ..)) => {
                let (a, b) = self.connective(p, BinOp::Imp)?;
                let t = self.child(1, Scope { drop_ccls: true, ..same }, |r| r.term(t, a))?;
                let e = self.child(2, same, |r| r.ctx(e, b))?;
                Ctx::Cons(Box::new(t), Box::new(e))
            }
            E::Cons(..) | E::ConsFo(..) => {
                if !matches!(self.st.prop_node(p)?, Prop::Quant(Quantifier::Forall, ..)) {
                    return Err(Error::ConstructorMismatch);
                }
                let (u, e) = match e {
                    E::Cons(t, e) => {
                        let T::Leaf(n) = t.as_ref() else { return Err(Error::ConstructorMismatch) };
                        (self.st.term(FoTerm::Sym(*n))?, e)
                    }
                    E::ConsFo(u, e) => (*u, e),
                    _ => return Err(Error::ConstructorMismatch),
                };
                let b = self.instance(p, u)?;
                Ctx::ConsFo(u, Box::new(self.child(1, same, |r| r.ctx(e, b))?))
            }
            E::CoLambda(n, a, e) => {
                let (l, b) = self.connective(p, BinOp::Minus)?;
                let given = self.normalized(*a)?;
                let scope = Scope { drop_ccls: true, ccl: Some((*n, b)), ..same };
                Ctx::CoLam(*n, given, Box::new(self.child(1, scope, |r| r.ctx(e, l))?))
            }
            E::Destruct(n, given, e) => {
                let Prop::Quant(Quantifier::Exists, _, s, _) = *self.st.prop_node(p)? else {
                    return Err(Error::ConstructorMismatch);
                };
                let u = self.st.term(FoTerm::Sym(*n))?;
                let b = self.instance(p, u)?;
                Ctx::Destruct(
                    *n,
                    *given,
                    Box::new(self.child(1, Scope { var: Some((*n, s)), ..same }, |r| r.ctx(e, b))?),
                )
            }
        })
    }

    fn recorded(&mut self, n: Name, a: PropId, c: &Command, p: PropId) -> R<()> {
        if self.st.text(n)? != "thesis" {
            return Err(Error::InvalidStatementWrapper);
        }
        let Some(f) = c.formula else { return Err(Error::InvalidStatementWrapper) };
        if self.normalized(a)? != p || self.normalized(f)? != p {
            return Err(Error::InvalidStatementWrapper);
        }
        Ok(())
    }

    fn read_body(&mut self, side: Side, p: PropId, pt: &ProofTerm, origin: Origin) -> R<Explicit> {
        let same = Scope::default();
        match (side, pt, origin) {
            (Side::Right, ProofTerm::Term(T::Mu(n, a, c)), Origin::Fellowship) if c.ctx == E::Leaf(*n) => {
                self.recorded(*n, *a, c, p)?;
                Ok(Explicit::Proof(self.child(1, same, |r| r.term(&c.term, p))?, vec![1]))
            }
            (Side::Left, ProofTerm::Ctx(E::MuTilde(n, a, c)), Origin::Fellowship) if c.term == T::Leaf(*n) => {
                self.recorded(*n, *a, c, p)?;
                Ok(Explicit::Refutation(self.child(2, same, |r| r.ctx(&c.ctx, p))?, vec![2]))
            }
            (_, _, Origin::Fellowship) => Err(Error::InvalidStatementWrapper),
            (Side::Right, ProofTerm::Term(t), Origin::Caller) => {
                let t = self.term(t, p)?;
                match t {
                    Term::Mu(n, a, c) if alpha_eq(self.st, a, p)? && proof_wrapper(n, p, &c) => {
                        Ok(Explicit::Proof(c.term, vec![1]))
                    }
                    t => Ok(Explicit::Proof(t, Vec::new())),
                }
            }
            (Side::Left, ProofTerm::Ctx(e), Origin::Caller) => {
                let e = self.ctx(e, p)?;
                match e {
                    Ctx::MuTilde(n, a, c) if alpha_eq(self.st, a, p)? && refutation_wrapper(n, p, &c) => {
                        Ok(Explicit::Refutation(c.ctx, vec![2]))
                    }
                    e => Ok(Explicit::Refutation(e, Vec::new())),
                }
            }
            _ => Err(Error::ConstructorMismatch),
        }
    }
}

pub enum Explicit {
    Proof(Term, Vec<u32>),
    Refutation(Ctx, Vec<u32>),
}

/// Elaborate first. Only the kernel may accept the resulting body.
pub fn elaborate(
    st: &mut Store,
    statement: &Statement<'_>,
    pt: &ProofTerm,
    origin: Origin,
) -> Result<Explicit, Refusal> {
    let at_root = |error| Refusal { error, path: Vec::new() };
    let affine = st.name("_").map_err(at_root)?;
    let mut sigma = statement.env.sign.clone();
    for &(n, s) in statement.refs {
        sigma.push(n, s);
    }
    let mut r = Reader {
        st,
        env: statement.env,
        logic: statement.logic,
        sigma,
        affine,
        hyps: Vec::new(),
        ccls: Vec::new(),
        floor: 0,
        path: Vec::new(),
        failed: None,
    };
    r.read_body(statement.side, statement.prop, pt, origin)
        .map_err(|error| Refusal { error, path: r.failed.unwrap_or_default() })
}

pub fn check(st: &mut Store, statement: &Statement<'_>, pt: &ProofTerm, origin: Origin) -> Result<Vec<Site>, Refusal> {
    let explicit = elaborate(st, statement, pt, origin)?;
    let (body, path) = match &explicit {
        Explicit::Proof(t, p) => (Body::Proof(t), p),
        Explicit::Refutation(e, p) => (Body::Refutation(e), p),
    };
    check_statement(st, statement.env, statement.logic, statement.prop, statement.refs, body, path.clone())
}
