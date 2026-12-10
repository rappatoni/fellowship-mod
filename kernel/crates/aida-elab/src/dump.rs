//! Canonical S-expressions of parse trees, for the differential test
//! against the wrapper's Lark grammar (`kernel/tools/parse_diff.py`, which
//! writes the same form from `core/ac/syntax.py`).
//!
//! Propositions `(true)` `(false)` `(sym N)` `(app P t)` `(neg A)` `(imp A B)`
//! `(minus A B)` `(and A B)` `(or A B)` `(forall (x y) S A)` `(exists ...)`;
//! terms `(tsym x)` `(tapp f a)`; sorts `(set)` `(bool)` `(ssym N)`
//! `(arr S T)`; proof terms `(mu x A (cmd T F C))` `(mutilde ...)`
//! `(lam x A T)` `(colam x A C)` `(sonc C T)` `(cons T C)` `(consfo u C)`
//! `(pair u T)` `(destruct x S C)` `(goal n)` `(deleg n)` `(laog n)`
//! `(geled n)` `(di x)` `(id x)`; `_T_` and `_F_` are `(di _T_)`, `(id _F_)`
//! as Lark reads them; F is `-` when the command has no formula.

use std::fmt::Write as _;

use aida_kernel::{BinOp, Error, FoTerm, Prop, PropId, Quantifier, Sort, SortId, Store, TermId};

use crate::syntax::{Annot, Command, Ctx, ProofTerm, Term};

// Every function writes into one buffer, so a dump is linear in the size of
// the tree (G2 review, condition 3: nesting strings by `format!` copied the
// inner text at every level).

type R = Result<(), Error>;

fn sort_into(st: &Store, s: SortId, out: &mut String) -> R {
    match st.sort_node(s)? {
        Sort::Set => out.push_str("(set)"),
        Sort::Prop => out.push_str("(bool)"),
        Sort::Sym(n) => {
            let _ = write!(out, "(ssym {})", st.text(*n)?);
        }
        Sort::Arr(a, b) => {
            out.push_str("(arr ");
            sort_into(st, *a, out)?;
            out.push(' ');
            sort_into(st, *b, out)?;
            out.push(')');
        }
    }
    Ok(())
}

fn term_into(st: &Store, t: TermId, out: &mut String) -> R {
    match st.term_node(t)? {
        FoTerm::Sym(n) => {
            let _ = write!(out, "(tsym {})", st.text(*n)?);
        }
        FoTerm::App(f, a) => {
            out.push_str("(tapp ");
            term_into(st, *f, out)?;
            out.push(' ');
            term_into(st, *a, out)?;
            out.push(')');
        }
    }
    Ok(())
}

fn prop_into(st: &Store, p: PropId, out: &mut String) -> R {
    match st.prop_node(p)? {
        Prop::True => out.push_str("(true)"),
        Prop::False => out.push_str("(false)"),
        Prop::Sym(n) => {
            let _ = write!(out, "(sym {})", st.text(*n)?);
        }
        Prop::App(q, t) => {
            out.push_str("(app ");
            prop_into(st, *q, out)?;
            out.push(' ');
            term_into(st, *t, out)?;
            out.push(')');
        }
        Prop::Neg(q) => {
            out.push_str("(neg ");
            prop_into(st, *q, out)?;
            out.push(')');
        }
        Prop::Bin(op, a, b) => {
            out.push_str(match op {
                BinOp::Imp => "(imp ",
                BinOp::Minus => "(minus ",
                BinOp::And => "(and ",
                BinOp::Or => "(or ",
            });
            prop_into(st, *a, out)?;
            out.push(' ');
            prop_into(st, *b, out)?;
            out.push(')');
        }
        Prop::Quant(q, names, s, body) => {
            out.push_str(match q {
                Quantifier::Forall => "(forall (",
                Quantifier::Exists => "(exists (",
            });
            for (i, n) in names.iter().enumerate() {
                if i > 0 {
                    out.push(' ');
                }
                out.push_str(st.text(*n)?);
            }
            out.push_str(") ");
            sort_into(st, *s, out)?;
            out.push(' ');
            prop_into(st, *body, out)?;
            out.push(')');
        }
    }
    Ok(())
}

fn annot_into(st: &Store, a: &Annot, out: &mut String) -> R {
    match a {
        Annot::Prop(p) => prop_into(st, *p, out),
        Annot::Sort(s) => sort_into(st, *s, out),
    }
}

fn command_into(st: &Store, c: &Command, out: &mut String) -> R {
    out.push_str("(cmd ");
    proof_into(st, &c.term, out)?;
    out.push(' ');
    match c.formula {
        Some(p) => prop_into(st, p, out)?,
        None => out.push('-'),
    }
    out.push(' ');
    refutation_into(st, &c.ctx, out)?;
    out.push(')');
    Ok(())
}

fn binder(st: &Store, tag: &str, x: aida_kernel::Name, out: &mut String) -> R {
    let _ = write!(out, "({tag} {} ", st.text(x)?);
    Ok(())
}

fn proof_into(st: &Store, t: &Term, out: &mut String) -> R {
    match t {
        Term::Mu(x, a, c) => {
            binder(st, "mu", *x, out)?;
            prop_into(st, *a, out)?;
            out.push(' ');
            command_into(st, c, out)?;
        }
        Term::Lambda(x, a, b) => {
            binder(st, "lam", *x, out)?;
            annot_into(st, a, out)?;
            out.push(' ');
            proof_into(st, b, out)?;
        }
        Term::Sonc(c, t2) => {
            out.push_str("(sonc ");
            refutation_into(st, c, out)?;
            out.push(' ');
            proof_into(st, t2, out)?;
        }
        Term::Pair(u, t2) => {
            out.push_str("(pair ");
            term_into(st, *u, out)?;
            out.push(' ');
            proof_into(st, t2, out)?;
        }
        Term::Goal(n) => {
            let _ = write!(out, "(goal {n}");
        }
        Term::Deleg(n) => {
            let _ = write!(out, "(deleg {n}");
        }
        Term::Leaf(x) => {
            let _ = write!(out, "(di {}", st.text(*x)?);
        }
        Term::TrueIntro => out.push_str("(di _T_"),
    }
    out.push(')');
    Ok(())
}

fn refutation_into(st: &Store, c: &Ctx, out: &mut String) -> R {
    match c {
        Ctx::MuTilde(x, a, cmd) => {
            binder(st, "mutilde", *x, out)?;
            prop_into(st, *a, out)?;
            out.push(' ');
            command_into(st, cmd, out)?;
        }
        Ctx::CoLambda(x, a, b) => {
            binder(st, "colam", *x, out)?;
            prop_into(st, *a, out)?;
            out.push(' ');
            refutation_into(st, b, out)?;
        }
        Ctx::Cons(t, rest) => {
            out.push_str("(cons ");
            proof_into(st, t, out)?;
            out.push(' ');
            refutation_into(st, rest, out)?;
        }
        Ctx::ConsFo(u, rest) => {
            out.push_str("(consfo ");
            term_into(st, *u, out)?;
            out.push(' ');
            refutation_into(st, rest, out)?;
        }
        Ctx::Destruct(x, s, b) => {
            binder(st, "destruct", *x, out)?;
            sort_into(st, *s, out)?;
            out.push(' ');
            refutation_into(st, b, out)?;
        }
        Ctx::Laog(n) => {
            let _ = write!(out, "(laog {n}");
        }
        Ctx::Geled(n) => {
            let _ = write!(out, "(geled {n}");
        }
        Ctx::Leaf(x) => {
            let _ = write!(out, "(id {}", st.text(*x)?);
        }
        Ctx::FalseElim => out.push_str("(id _F_"),
    }
    out.push(')');
    Ok(())
}

fn into_string(f: impl FnOnce(&mut String) -> R) -> Result<String, Error> {
    let mut out = String::new();
    f(&mut out)?;
    Ok(out)
}

pub fn sort(st: &Store, s: SortId) -> Result<String, Error> {
    into_string(|out| sort_into(st, s, out))
}

pub fn term(st: &Store, t: TermId) -> Result<String, Error> {
    into_string(|out| term_into(st, t, out))
}

pub fn prop(st: &Store, p: PropId) -> Result<String, Error> {
    into_string(|out| prop_into(st, p, out))
}

pub fn proof_term(st: &Store, pt: &ProofTerm) -> Result<String, Error> {
    into_string(|out| match pt {
        ProofTerm::Term(t) => proof_into(st, t, out),
        ProofTerm::Ctx(c) => refutation_into(st, c, out),
    })
}
