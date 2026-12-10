//! Explicit proof terms, the checker's input (SPEC A.1, C.4, F): every
//! command carries its formula, every λ, `*` and pair is resolved.

use crate::store::{Name, PropId, SortId, TermId};

/// An obligation (`?k`, `k?`) or a delegation (`!k`, `k!`).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum SiteKind {
    Obligation,
    Delegation,
}

/// A proof (SPEC A.4).
#[derive(Clone, PartialEq, Eq, Debug)]
pub enum Term {
    /// `x`: a hypothesis or a theorem
    Var(Name),
    /// `μx:A.<t:P:e>`
    Mu(Name, PropId, Box<Cmd>),
    /// `λx:A.t`
    Lam(Name, PropId, Box<Term>),
    /// `λx:S.t`
    LamFo(Name, SortId, Box<Term>),
    /// `e*t`, subtraction introduction
    Sub(Box<Ctx>, Box<Term>),
    /// `(u,t)`, existential introduction
    Pair(TermId, Box<Term>),
    /// `_T_`
    TrueIntro,
    /// `?k`, `!k`
    Site(SiteKind, String),
}

/// A refutation (SPEC A.5).
#[derive(Clone, PartialEq, Eq, Debug)]
pub enum Ctx {
    /// `α`: a conclusion or a denial
    Var(Name),
    /// `μ'x:A.<t:P:e>`
    MuTilde(Name, PropId, Box<Cmd>),
    /// `t*e`, implication elimination
    Cons(Box<Term>, Box<Ctx>),
    /// `u*e`, universal elimination
    ConsFo(TermId, Box<Ctx>),
    /// `λx:A.e`, the co-abstraction
    CoLam(Name, PropId, Box<Ctx>),
    /// `(x:S).e`, existential elimination
    Destruct(Name, SortId, Box<Ctx>),
    /// `_F_`
    FalseElim,
    /// `k?`, `k!`
    Site(SiteKind, String),
}

/// `<t:P:e>`.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Cmd {
    pub term: Term,
    pub formula: PropId,
    pub ctx: Ctx,
}
