//! Fellowship's printing (SPEC C.3), in ASCII as machine payloads use it.
//!
//! Propositions: binary connectives without spaces, priorities `-` 4 (left
//! associative), `->` 6 (right), `\/` 8 (left), `/\` 10 (left); `~` takes its
//! operand at 12; a quantifier is parenthesised unless it stands at the top
//! (priority 0); an application prints `P x`, `P (f x)`.  Sorts: `->` with a
//! parenthesised arrow on the left.  Proof terms: the parenthesisations of
//! SPEC C.3; commands `<t||e>` ([`Commands::Fellowship`]) or the kernel's
//! `<t:P:e>` ([`Commands::Kernel`], `<t::e>` without a formula).

use std::cell::Cell;
use std::fmt::Write as _;

use aida_kernel::{BinOp, Error, FoTerm, Name, Prop, PropId, Quantifier, Sort, SortId, Store, TermId};

use crate::syntax::{Annot, Command, Ctx, ProofTerm, Term};

/// How commands are written.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Commands {
    /// `<t||e>`, Fellowship's printing; formulas are left out
    Fellowship,
    /// `<t:P:e>`, the kernel's syntax (SPEC C.4)
    Kernel,
    /// `<t:P:e>` with Fellowship's parentheses: certificate terms written
    /// from Fellowship's text (kernel/tools/trace_to_cert.py)
    Traced,
}

type R<T> = Result<T, Error>;

thread_local! {
    static NESTED: Cell<bool> = const { Cell::new(false) };
}

/// Runs `f` with every quantifier printed over its one name, never merged with the next
/// (D-02): the text that goes to Fellowship, which reads `forall x,y:S` as one quantifier over
/// two names (P37 review, condition 2).
pub fn nested<T>(f: impl FnOnce() -> T) -> T {
    let before = NESTED.with(|n| n.replace(true));
    let r = f();
    NESTED.with(|n| n.set(before));
    r
}

pub fn sort(st: &Store, s: SortId) -> R<String> {
    sort_style(st, s, false)
}

/// A sort in Fellowship's command language (SPEC C.2): grouped with `[ ]`.
pub fn sort_command(st: &Store, s: SortId) -> R<String> {
    sort_style(st, s, true)
}

fn sort_style(st: &Store, s: SortId, command: bool) -> R<String> {
    Ok(match st.sort_node(s)? {
        Sort::Set => "type".to_owned(),
        Sort::Prop => "bool".to_owned(),
        Sort::Sym(n) => st.text(*n)?.to_owned(),
        Sort::Arr(a, b) => {
            let left = sort_style(st, *a, command)?;
            let left = match (st.sort_node(*a)?, command) {
                (Sort::Arr(..), false) => format!("({left})"),
                (Sort::Arr(..), true) => format!("[{left}]"),
                _ => left,
            };
            format!("{left}->{}", sort_style(st, *b, command)?)
        }
    })
}

pub fn term(st: &Store, t: TermId) -> R<String> {
    Ok(match st.term_node(t)? {
        FoTerm::Sym(n) => st.text(*n)?.to_owned(),
        FoTerm::App(f, a) => match st.term_node(*a)? {
            FoTerm::Sym(n) => format!("{} {}", term(st, *f)?, st.text(*n)?),
            FoTerm::App(..) => format!("{} ({})", term(st, *f)?, term(st, *a)?),
        },
    })
}

pub fn prop(st: &Store, p: PropId) -> R<String> {
    let mut out = String::new();
    prop_into(st, p, 0, false, false, &mut out)?;
    Ok(out)
}

/// A proposition in Fellowship's command language (SPEC C.2), as declarations,
/// statements and cut formulas are written: an application `P[u]`, sorts grouped with
/// `[ ]`; otherwise as printed.
pub fn prop_command(st: &Store, p: PropId) -> R<String> {
    let mut out = String::new();
    prop_into(st, p, 0, false, true, &mut out)?;
    Ok(out)
}

fn prop_into(st: &Store, p: PropId, parent: u8, assoc: bool, command: bool, out: &mut String) -> R<()> {
    match st.prop_node(p)? {
        Prop::True => out.push_str("true"),
        Prop::False => out.push_str("false"),
        Prop::Sym(n) => out.push_str(st.text(*n)?),
        Prop::App(q, t) => {
            // a head other than a name or an application is ill-sorted and
            // Fellowship never prints it; parenthesised, it reads back (SPEC C.3)
            let wrap = matches!(st.prop_node(*q)?, Prop::Neg(_) | Prop::Bin(..) | Prop::Quant(..));
            if wrap {
                out.push('(');
            }
            prop_into(st, *q, 0, false, command, out)?;
            if wrap {
                out.push(')');
            }
            match st.term_node(*t)? {
                _ if command => {
                    let _ = write!(out, "[{}]", term(st, *t)?);
                }
                FoTerm::Sym(n) => {
                    out.push(' ');
                    out.push_str(st.text(*n)?);
                }
                FoTerm::App(..) => {
                    let _ = write!(out, " ({})", term(st, *t)?);
                }
            }
        }
        Prop::Neg(q) => {
            out.push('~');
            prop_into(st, *q, 12, false, command, out)?;
        }
        Prop::Bin(op, a, b) => {
            let (symbol, prio, assoc_left, assoc_right) = match op {
                BinOp::And => ("/\\", 10, true, false),
                BinOp::Or => ("\\/", 8, true, false),
                BinOp::Imp => ("->", 6, false, true),
                BinOp::Minus => ("-", 4, true, false),
            };
            let wrap = prio < parent || (prio == parent && !assoc);
            if wrap {
                out.push('(');
            }
            prop_into(st, *a, prio, assoc_left, command, out)?;
            out.push_str(symbol);
            prop_into(st, *b, prio, assoc_right, command, out)?;
            if wrap {
                out.push(')');
            }
        }
        Prop::Quant(q, names, s, body) => {
            let wrap = parent > 0;
            if wrap {
                out.push('(');
            }
            out.push_str(match q {
                Quantifier::Forall => "forall ",
                Quantifier::Exists => "exists ",
            });
            // consecutive quantifiers of one kind over one sort are written as one, as
            // Fellowship writes a quantifier over several names and Kirchner's notation collapses
            // them (D-02: the nodes bind one name each); not in text for Fellowship (`nested`)
            let mut all: Vec<Name> = names.clone();
            let mut inner = *body;
            let merge = !NESTED.with(Cell::get);
            while let (true, Prop::Quant(q2, more, s2, b2)) = (merge, st.prop_node(inner)?) {
                if q2 != q || s2 != s {
                    break;
                }
                all.extend(more.iter().copied());
                inner = *b2;
            }
            for (i, n) in all.iter().enumerate() {
                if i > 0 {
                    out.push(',');
                }
                out.push_str(st.text(*n)?);
            }
            let _ = write!(out, ":{},", sort_style(st, *s, command)?);
            prop_into(st, inner, 0, false, command, out)?;
            if wrap {
                out.push(')');
            }
        }
    }
    Ok(())
}

fn annot(st: &Store, a: &Annot) -> R<String> {
    match a {
        Annot::Prop(p) => prop(st, *p),
        Annot::Sort(s) => sort(st, *s),
    }
}

/// An explicit proof of the kernel's (`aida_kernel::Term`) printed in `mode`: with
/// [`Commands::Fellowship`], as Fellowship prints the term of a proof state (the proof-state
/// engine's payload; plan item 32 f).
pub fn explicit_term(st: &Store, t: &aida_kernel::Term, mode: Commands) -> R<String> {
    let mut out = String::new();
    term_into(st, &crate::close::syntax_term(t), mode, &mut out)?;
    Ok(out)
}

/// An explicit refutation of the kernel's, printed in `mode`.
pub fn explicit_ctx(st: &Store, e: &aida_kernel::Ctx, mode: Commands) -> R<String> {
    let mut out = String::new();
    ctx_into(st, &crate::close::syntax_ctx(e), mode, &mut out)?;
    Ok(out)
}

pub fn proof_term(st: &Store, pt: &ProofTerm, mode: Commands) -> R<String> {
    let mut out = String::new();
    match pt {
        ProofTerm::Term(t) => term_into(st, t, mode, &mut out)?,
        ProofTerm::Ctx(c) => ctx_into(st, c, mode, &mut out)?,
    }
    Ok(out)
}

fn command_into(st: &Store, c: &Command, mode: Commands, out: &mut String) -> R<()> {
    out.push('<');
    term_into(st, &c.term, mode, out)?;
    match (mode, c.formula) {
        (Commands::Kernel | Commands::Traced, Some(p)) => {
            let _ = write!(out, ":{}:", prop(st, p)?);
        }
        (Commands::Kernel | Commands::Traced, None) => out.push_str("::"),
        (Commands::Fellowship, _) => out.push_str("||"),
    }
    ctx_into(st, &c.ctx, mode, out)?;
    out.push('>');
    Ok(())
}

pub(crate) fn term_into(st: &Store, t: &Term, mode: Commands, out: &mut String) -> R<()> {
    match t {
        Term::Goal(n) => {
            out.push('?');
            out.push_str(n);
        }
        Term::Deleg(n) => {
            out.push('!');
            out.push_str(n);
        }
        Term::TrueIntro => out.push_str("_T_"),
        Term::Leaf(x) => out.push_str(st.text(*x)?),
        Term::Lambda(x, a, body) => {
            let _ = write!(out, "\\{}:{}.", st.text(*x)?, annot(st, a)?);
            let wrap = matches!(**body, Term::Sonc(..));
            if wrap {
                out.push('(');
            }
            term_into(st, body, mode, out)?;
            if wrap {
                out.push(')');
            }
        }
        Term::Sonc(c, t2) => {
            // Fellowship leaves a co-abstraction ending in a destructor bare,
            // which can be read two ways (SPEC C.3); the kernel's syntax does not
            let wrap = matches!(**c, Ctx::Cons(..) | Ctx::ConsFo(..) | Ctx::Destruct(..))
                || (mode == Commands::Kernel && ends_in_destruct(c));
            if wrap {
                out.push('(');
            }
            ctx_into(st, c, mode, out)?;
            if wrap {
                out.push(')');
            }
            out.push('*');
            term_into(st, t2, mode, out)?;
        }
        Term::Pair(u, t2) => {
            let _ = write!(out, "({},", term(st, *u)?);
            term_into(st, t2, mode, out)?;
            out.push(')');
        }
        Term::Mu(x, a, c) => {
            let _ = write!(out, ";:{}:{}.", st.text(*x)?, prop(st, *a)?);
            command_into(st, c, mode, out)?;
        }
    }
    Ok(())
}

fn ends_in_destruct(c: &Ctx) -> bool {
    match c {
        Ctx::CoLambda(_, _, b) => ends_in_destruct(b),
        Ctx::Destruct(..) => true,
        _ => false,
    }
}

pub(crate) fn ctx_into(st: &Store, c: &Ctx, mode: Commands, out: &mut String) -> R<()> {
    match c {
        Ctx::Laog(n) => {
            out.push_str(n);
            out.push('?');
        }
        Ctx::Geled(n) => {
            out.push_str(n);
            out.push('!');
        }
        Ctx::FalseElim => out.push_str("_F_"),
        Ctx::Leaf(x) => out.push_str(st.text(*x)?),
        Ctx::Cons(t, rest) => {
            let wrap = matches!(**t, Term::Sonc(..));
            if wrap {
                out.push('(');
            }
            term_into(st, t, mode, out)?;
            if wrap {
                out.push(')');
            }
            out.push('*');
            ctx_into(st, rest, mode, out)?;
        }
        Ctx::ConsFo(u, rest) => {
            let _ = write!(out, "{}*", term(st, *u)?);
            ctx_into(st, rest, mode, out)?;
        }
        Ctx::CoLambda(x, a, body) => {
            let _ = write!(out, "\\{}:{}.", st.text(*x)?, prop(st, *a)?);
            let wrap = matches!(**body, Ctx::Cons(..) | Ctx::ConsFo(..));
            if wrap {
                out.push('(');
            }
            ctx_into(st, body, mode, out)?;
            if wrap {
                out.push(')');
            }
        }
        Ctx::Destruct(x, s, body) => {
            let _ = write!(out, "({}:{}).", st.text(*x)?, sort(st, *s)?);
            ctx_into(st, body, mode, out)?;
        }
        Ctx::MuTilde(x, a, cmd) => {
            let _ = write!(out, ";:'{}:{}.", st.text(*x)?, prop(st, *a)?);
            command_into(st, cmd, mode, out)?;
        }
    }
    Ok(())
}
