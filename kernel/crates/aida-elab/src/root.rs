//! Recognition of a statement wrapper (SPEC A.6 and F.5).
use aida_kernel::{Cmd, Ctx, Name, PropId, Term};

/// A recorded statement includes the wrapper made when Fellowship opened it.
/// A caller may instead supply an ordinary cut of precisely that shape.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Origin {
    Fellowship,
    Caller,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Variable {
    Hyp(Name),
    Ccl(Name),
}

impl Variable {
    fn in_cmd(self, cmd: &Cmd) -> bool {
        self.in_term(&cmd.term) || self.in_ctx(&cmd.ctx)
    }

    fn in_term(self, t: &Term) -> bool {
        match t {
            Term::Var(n) => self == Self::Hyp(*n),
            Term::Mu(n, _, cmd) => self != Self::Ccl(*n) && self.in_cmd(cmd),
            Term::Lam(n, _, t) => self != Self::Hyp(*n) && self.in_term(t),
            Term::LamFo(_, _, t) | Term::Pair(_, t) => self.in_term(t),
            Term::Sub(e, t) => self.in_ctx(e) || self.in_term(t),
            Term::TrueIntro | Term::Site(..) => false,
        }
    }

    fn in_ctx(self, e: &Ctx) -> bool {
        match e {
            Ctx::Var(n) => self == Self::Ccl(*n),
            Ctx::MuTilde(n, _, cmd) => self != Self::Hyp(*n) && self.in_cmd(cmd),
            Ctx::CoLam(n, _, e) => self != Self::Ccl(*n) && self.in_ctx(e),
            Ctx::Destruct(_, _, e) | Ctx::ConsFo(_, e) => self.in_ctx(e),
            Ctx::Cons(t, e) => self.in_term(t) || self.in_ctx(e),
            Ctx::FalseElim | Ctx::Site(..) => false,
        }
    }
}

/// A caller-supplied outer command can be peeled only when its result is
/// passed straight through and the binder has no use in the retained body.
pub(crate) fn proof_wrapper(name: Name, formula: PropId, cmd: &Cmd) -> bool {
    cmd.formula == formula && matches!(cmd.ctx, Ctx::Var(n) if n == name) && !Variable::Ccl(name).in_term(&cmd.term)
}

pub(crate) fn refutation_wrapper(name: Name, formula: PropId, cmd: &Cmd) -> bool {
    cmd.formula == formula && matches!(cmd.term, Term::Var(n) if n == name) && !Variable::Hyp(name).in_ctx(&cmd.ctx)
}
