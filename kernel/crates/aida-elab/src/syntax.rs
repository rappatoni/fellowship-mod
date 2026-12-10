//! Proof terms as read, before the reader resolves them (SPEC C.4, F).
//!
//! λ, `*` and pairs are kept as printed: a λ's annotation may be a
//! proposition or a sort, `x*e` with a lone name on the left is [`Ctx::Cons`]
//! whatever `x` turns out to be, and only a juxtaposition of first-order
//! atoms or a referent makes [`Ctx::ConsFo`].  Resolution (SPEC F.2) is a
//! later step.

use aida_kernel::{Name, PropId, SortId, TermId};

/// Labels used in evaluated normal forms (core/ac/syntax.py, SITE_LABELS).
pub(crate) fn site_label(text: &str) -> bool {
    matches!(text, "IN" | "OUT" | "UNDEC")
}

pub(crate) fn labelled_site(st: &aida_kernel::Store, t: TermId) -> Result<Option<Term>, aida_kernel::Error> {
    let aida_kernel::FoTerm::Sym(n) = st.term_node(t)? else { return Ok(None) };
    let name = st.text(*n)?;
    if let Some(label) = name.strip_prefix('?').filter(|s| site_label(s)) {
        return Ok(Some(Term::Goal(label.into())));
    }
    if let Some(label) = name.strip_prefix('!').filter(|s| site_label(s)) {
        return Ok(Some(Term::Deleg(label.into())));
    }
    Ok(None)
}

/// A binder's annotation: a proposition, or a sort where it does not read
/// as one (`type`, `bool`).
#[derive(Clone, PartialEq, Eq, Debug)]
pub enum Annot {
    Prop(PropId),
    Sort(SortId),
}

/// A proof (SPEC A.1, terms).
#[derive(Clone, PartialEq, Eq, Debug)]
pub enum Term {
    /// `μx:A.<t:P:e>`
    Mu(Name, PropId, Box<Command>),
    /// `λx:A.t`, propositional or first-order
    Lambda(Name, Annot, Box<Term>),
    /// `e*t`
    Sonc(Box<Ctx>, Box<Term>),
    /// `(u,t)`
    Pair(TermId, Box<Term>),
    /// `?k`
    Goal(String),
    /// `!k`
    Deleg(String),
    /// `x`
    Leaf(Name),
    /// `_T_`
    TrueIntro,
}

/// A refutation (SPEC A.1, contexts).
#[derive(Clone, PartialEq, Eq, Debug)]
pub enum Ctx {
    /// `μ'x:A.<t:P:e>`
    MuTilde(Name, PropId, Box<Command>),
    /// `λx:A.e`, the co-abstraction
    CoLambda(Name, PropId, Box<Ctx>),
    /// `t*e`
    Cons(Box<Term>, Box<Ctx>),
    /// `u*e` with `u` first order beyond doubt (an application or a referent)
    ConsFo(TermId, Box<Ctx>),
    /// `(x:S).e`
    Destruct(Name, SortId, Box<Ctx>),
    /// `k?`
    Laog(String),
    /// `k!`
    Geled(String),
    /// `α`
    Leaf(Name),
    /// `_F_`
    FalseElim,
}

/// `<t:P:e>`; `formula` is `None` for `<t::e>` and Fellowship's `<t||e>`.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Command {
    pub term: Term,
    pub formula: Option<PropId>,
    pub ctx: Ctx,
}

/// A parsed proof term: a proof or a refutation.
#[derive(Clone, PartialEq, Eq, Debug)]
pub enum ProofTerm {
    Term(Term),
    Ctx(Ctx),
}
