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

use aida_kernel::{BinOp, Error, FoTerm, Prop, PropId, Quantifier, Sort, SortId, Store, TermId};

use crate::syntax::{Annot, Command, Ctx, ProofTerm, Term};

type R = Result<String, Error>;

pub fn sort(st: &Store, s: SortId) -> R {
    Ok(match st.sort_node(s)? {
        Sort::Set => "(set)".into(),
        Sort::Prop => "(bool)".into(),
        Sort::Sym(n) => format!("(ssym {})", st.text(*n)?),
        Sort::Arr(a, b) => format!("(arr {} {})", sort(st, *a)?, sort(st, *b)?),
    })
}

pub fn term(st: &Store, t: TermId) -> R {
    Ok(match st.term_node(t)? {
        FoTerm::Sym(n) => format!("(tsym {})", st.text(*n)?),
        FoTerm::App(f, a) => format!("(tapp {} {})", term(st, *f)?, term(st, *a)?),
    })
}

pub fn prop(st: &Store, p: PropId) -> R {
    Ok(match st.prop_node(p)? {
        Prop::True => "(true)".into(),
        Prop::False => "(false)".into(),
        Prop::Sym(n) => format!("(sym {})", st.text(*n)?),
        Prop::App(q, t) => format!("(app {} {})", prop(st, *q)?, term(st, *t)?),
        Prop::Neg(q) => format!("(neg {})", prop(st, *q)?),
        Prop::Bin(op, a, b) => {
            let tag = match op {
                BinOp::Imp => "imp",
                BinOp::Minus => "minus",
                BinOp::And => "and",
                BinOp::Or => "or",
            };
            format!("({tag} {} {})", prop(st, *a)?, prop(st, *b)?)
        }
        Prop::Quant(q, names, s, body) => {
            let tag = match q {
                Quantifier::Forall => "forall",
                Quantifier::Exists => "exists",
            };
            let names: Result<Vec<&str>, Error> = names.iter().map(|n| st.text(*n)).collect();
            format!("({tag} ({}) {} {})", names?.join(" "), sort(st, *s)?, prop(st, *body)?)
        }
    })
}

fn annot(st: &Store, a: &Annot) -> R {
    match a {
        Annot::Prop(p) => prop(st, *p),
        Annot::Sort(s) => sort(st, *s),
    }
}

fn command(st: &Store, c: &Command) -> R {
    let f = match c.formula {
        Some(p) => prop(st, p)?,
        None => "-".into(),
    };
    Ok(format!("(cmd {} {f} {})", proof(st, &c.term)?, refutation(st, &c.ctx)?))
}

fn proof(st: &Store, t: &Term) -> R {
    Ok(match t {
        Term::Mu(x, a, c) => format!("(mu {} {} {})", st.text(*x)?, prop(st, *a)?, command(st, c)?),
        Term::Lambda(x, a, b) => format!("(lam {} {} {})", st.text(*x)?, annot(st, a)?, proof(st, b)?),
        Term::Sonc(c, t2) => format!("(sonc {} {})", refutation(st, c)?, proof(st, t2)?),
        Term::Pair(u, t2) => format!("(pair {} {})", term(st, *u)?, proof(st, t2)?),
        Term::Goal(n) => format!("(goal {n})"),
        Term::Deleg(n) => format!("(deleg {n})"),
        Term::Leaf(x) => format!("(di {})", st.text(*x)?),
        Term::TrueIntro => "(di _T_)".into(),
    })
}

fn refutation(st: &Store, c: &Ctx) -> R {
    Ok(match c {
        Ctx::MuTilde(x, a, cmd) => format!("(mutilde {} {} {})", st.text(*x)?, prop(st, *a)?, command(st, cmd)?),
        Ctx::CoLambda(x, a, b) => format!("(colam {} {} {})", st.text(*x)?, prop(st, *a)?, refutation(st, b)?),
        Ctx::Cons(t, rest) => format!("(cons {} {})", proof(st, t)?, refutation(st, rest)?),
        Ctx::ConsFo(u, rest) => format!("(consfo {} {})", term(st, *u)?, refutation(st, rest)?),
        Ctx::Destruct(x, s, b) => format!("(destruct {} {} {})", st.text(*x)?, sort(st, *s)?, refutation(st, b)?),
        Ctx::Laog(n) => format!("(laog {n})"),
        Ctx::Geled(n) => format!("(geled {n})"),
        Ctx::Leaf(x) => format!("(id {})", st.text(*x)?),
        Ctx::FalseElim => "(id _F_)".into(),
    })
}

pub fn proof_term(st: &Store, pt: &ProofTerm) -> R {
    match pt {
        ProofTerm::Term(t) => proof(st, t),
        ProofTerm::Ctx(c) => refutation(st, c),
    }
}
