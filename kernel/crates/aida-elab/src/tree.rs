//! The term of a proof state as the wrapper's tree (kernel/PLAN.md 4.4, `proof-term-tree`;
//! plan item 34 c).  AI-written (Claude Opus 5.5) from kernel/SPEC.org; GPL-3.0-only.
//!
//! The kernel backend hands the wrapper the term it holds, not its printing: the tree is the
//! one the wrapper's grammar (`wrapper.rs`, Lark) reads from the term as Fellowship prints it
//! (`print.rs`, [`Commands::Fellowship`](crate::print::Commands)), built from the term itself.
//! The reading's rules are kept: a lone name is `DI` in a proof and `ID` in a refutation; a
//! first-order argument that is one name (not a referent) is read as a proof, `Cons(DI x, e)`,
//! and the declarations decide later (`core/ac/resolve.py`), as they decide for a read term; a
//! λ over a sort keeps the sort as the proposition it reads as (`N`, `N->M`); `_T_` and `_F_`
//! are names.  What the wrapper's grammar cannot read (`/\`, `\/`, a binder over `type` or
//! `bool`, a proof variable written as a referent) is refused here as it is refused there.
//!
//! One printing reads two ways (SPEC C.3): a co-abstraction ending in a destructor on the left
//! of `*` is printed bare, and the grammar splits the chain after its longest readable left
//! part.  The tree here is the term's own structure; `kernel/tools/replay_engine.py
//! --trees` compares it with the reading of the printed term on every recorded state.

use aida_kernel::{BinOp, FoTerm, Name, Prop, PropId, Quantifier, Sort, SortId, Store, TermId};

use crate::close::{syntax_ctx, syntax_term};
use crate::syntax::{Annot, Command, Ctx, Term};
use crate::wrapper::{WOp, WProof, WProp, WSort, WTerm};

type R<T> = Result<T, String>;

/// A proof of the kernel's as the wrapper's tree.
pub fn proof(st: &Store, t: &aida_kernel::Term) -> R<WProof> {
    term(st, &syntax_term(t))
}

/// A refutation of the kernel's as the wrapper's tree.
pub fn refutation(st: &Store, e: &aida_kernel::Ctx) -> R<WProof> {
    ctx(st, &syntax_ctx(e))
}

fn text(st: &Store, n: Name) -> R<String> {
    st.text(n).map(str::to_owned).map_err(|e| format!("{e:?}"))
}

/// A name in a proof's place: a referent (`?x`, `!x`) reads as a first-order term there.
fn proof_name(st: &Store, n: Name) -> R<String> {
    let s = text(st, n)?;
    if s.starts_with(['?', '!']) {
        return Err(format!("'{s}' reads as a referent, not a proof"));
    }
    Ok(s)
}

pub fn sort(st: &Store, s: SortId) -> R<WSort> {
    Ok(match st.sort_node(s).map_err(|e| format!("{e:?}"))? {
        Sort::Set => WSort::Set,
        Sort::Prop => WSort::Prop,
        Sort::Sym(n) => WSort::Sym(text(st, *n)?),
        Sort::Arr(a, b) => WSort::Arr(Box::new(sort(st, *a)?), Box::new(sort(st, *b)?)),
    })
}

pub fn foterm(st: &Store, t: TermId) -> R<WTerm> {
    Ok(match st.term_node(t).map_err(|e| format!("{e:?}"))? {
        FoTerm::Sym(n) => WTerm::Sym(text(st, *n)?),
        FoTerm::App(f, a) => WTerm::App(Box::new(foterm(st, *f)?), Box::new(foterm(st, *a)?)),
    })
}

pub fn prop(st: &Store, p: PropId) -> R<WProp> {
    Ok(match st.prop_node(p).map_err(|e| format!("{e:?}"))? {
        Prop::True => WProp::True,
        Prop::False => WProp::False,
        Prop::Sym(n) => WProp::Sym(text(st, *n)?),
        Prop::App(q, t) => WProp::App(Box::new(prop(st, *q)?), foterm(st, *t)?),
        Prop::Neg(q) => WProp::Neg(Box::new(prop(st, *q)?)),
        Prop::Bin(op, a, b) => {
            let op = match op {
                BinOp::Imp => WOp::Imp,
                BinOp::Minus => WOp::Minus,
                BinOp::And | BinOp::Or => return Err("the wrapper's grammar has no /\\ or \\/".to_owned()),
            };
            WProp::Bin(op, Box::new(prop(st, *a)?), Box::new(prop(st, *b)?))
        }
        Prop::Quant(q, names, s, body) => WProp::Quant(
            matches!(q, Quantifier::Forall),
            names.iter().map(|n| text(st, *n)).collect::<R<Vec<_>>>()?,
            sort(st, *s)?,
            Box::new(prop(st, *body)?),
        ),
    })
}

/// A sort in a λ's annotation, read as a proposition (`N`, `N->M`).
fn sort_as_prop(st: &Store, s: SortId) -> R<WProp> {
    match st.sort_node(s).map_err(|e| format!("{e:?}"))? {
        Sort::Sym(n) => Ok(WProp::Sym(text(st, *n)?)),
        Sort::Arr(a, b) => Ok(WProp::Bin(WOp::Imp, Box::new(sort_as_prop(st, *a)?), Box::new(sort_as_prop(st, *b)?))),
        Sort::Set | Sort::Prop => Err("the wrapper's grammar reads no binder over type or bool".to_owned()),
    }
}

fn annot(st: &Store, a: &Annot) -> R<WProp> {
    match a {
        Annot::Prop(p) => prop(st, *p),
        Annot::Sort(s) => sort_as_prop(st, *s),
    }
}

fn command(st: &Store, c: &Command) -> R<(WProof, WProof)> {
    Ok((term(st, &c.term)?, ctx(st, &c.ctx)?))
}

pub fn term(st: &Store, t: &Term) -> R<WProof> {
    Ok(match t {
        Term::Goal(n) => WProof::Goal(n.clone(), None),
        Term::Deleg(n) => WProof::Deleg(n.clone(), None),
        Term::TrueIntro => WProof::Di("_T_".to_owned(), None),
        Term::Leaf(x) => WProof::Di(proof_name(st, *x)?, None),
        Term::Lambda(x, a, b) => WProof::Lamda(text(st, *x)?, annot(st, a)?, Box::new(term(st, b)?)),
        Term::Sonc(c, t2) => WProof::Sonc(Box::new(ctx(st, c)?), Box::new(term(st, t2)?)),
        Term::Pair(u, t2) => WProof::Pair(foterm(st, *u)?, Box::new(term(st, t2)?)),
        Term::Mu(x, a, c) => {
            let (t2, e) = command(st, c)?;
            WProof::Mu(text(st, *x)?, prop(st, *a)?, Box::new(t2), Box::new(e))
        }
    })
}

pub fn ctx(st: &Store, e: &Ctx) -> R<WProof> {
    Ok(match e {
        Ctx::Laog(n) => WProof::Laog(n.clone(), None),
        Ctx::Geled(n) => WProof::Geled(n.clone(), None),
        Ctx::FalseElim => WProof::Id("_F_".to_owned(), None),
        Ctx::Leaf(x) => WProof::Id(proof_name(st, *x)?, None),
        Ctx::Cons(t, rest) => WProof::Cons(Box::new(term(st, t)?), Box::new(ctx(st, rest)?)),
        Ctx::ConsFo(u, rest) => {
            let rest = Box::new(ctx(st, rest)?);
            match st.term_node(*u).map_err(|e| format!("{e:?}"))? {
                FoTerm::Sym(n) if !text(st, *n)?.starts_with(['?', '!']) => {
                    WProof::Cons(Box::new(WProof::Di(text(st, *n)?, None)), rest)
                }
                _ => WProof::ConsFo(foterm(st, *u)?, rest),
            }
        }
        Ctx::CoLambda(x, a, b) => WProof::Admal(text(st, *x)?, prop(st, *a)?, Box::new(ctx(st, b)?)),
        Ctx::Destruct(x, s, b) => WProof::Destruct(text(st, *x)?, sort(st, *s)?, Box::new(ctx(st, b)?)),
        Ctx::MuTilde(x, a, c) => {
            let (t2, e2) = command(st, c)?;
            WProof::Mutilde(text(st, *x)?, prop(st, *a)?, Box::new(t2), Box::new(e2))
        }
    })
}
