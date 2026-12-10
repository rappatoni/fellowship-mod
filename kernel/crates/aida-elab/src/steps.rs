//! The Fellowship steps that build an explicit term (SPEC Part B; the inverse of
//! kernel/tools/trace_to_cert.py), for the audit's Rocq leg (kernel/PLAN.md §7): replayed
//! in Fellowship, `qed.` and `checkout proof term coq.` export the term.
//!
//! Each node is built by the step of Part B's table at its goal, children in order; the
//! goals a step makes come first and in order, and a closed goal hands the focus to the
//! next, so a walk in printing order (pre-order) visits the goals in Fellowship's order.
//! A context leaf is `moxia x`: a visible conclusion, else a denial, as the checker's leaf.
//! An open site has no step: close the certificate first (close.rs).

use std::fmt::Write as _;

use aida_kernel::{Cmd, Ctx, Side, Term};

use crate::cert::{code, load};
use crate::elaborate::{elaborate, Explicit, Statement};
use crate::print;
use crate::root::Origin;

type R<T> = Result<T, String>;

struct Steps<'a> {
    st: &'a aida_kernel::Store,
    out: Vec<String>,
}

impl Steps<'_> {
    fn name(&self, n: aida_kernel::Name) -> R<String> {
        self.st.text(n).map(str::to_owned).map_err(|e| format!("{e:?}"))
    }

    fn cut(&mut self, x: aida_kernel::Name, c: &Cmd) -> R<()> {
        let formula = print::prop_command(self.st, c.formula).map_err(|e| format!("{e:?}"))?;
        self.out.push(format!("cut ({formula}) {}.", self.name(x)?));
        self.term(&c.term)?;
        self.ctx(&c.ctx)
    }

    fn witness(&mut self, u: aida_kernel::TermId) -> R<()> {
        let u = print::term(self.st, u).map_err(|e| format!("{e:?}"))?;
        self.out.push(format!("elim [{u}]."));
        Ok(())
    }

    fn term(&mut self, t: &Term) -> R<()> {
        match t {
            Term::Var(x) => self.out.push(format!("axiom {}.", self.name(*x)?)),
            Term::Mu(x, _, c) => self.cut(*x, c)?,
            Term::Lam(x, _, b) | Term::LamFo(x, _, b) => {
                self.out.push(format!("elim {}.", self.name(*x)?));
                self.term(b)?;
            }
            Term::Sub(e, t) => {
                self.out.push("elim.".into());
                self.ctx(e)?;
                self.term(t)?;
            }
            Term::Pair(u, t) => {
                self.witness(*u)?;
                self.term(t)?;
            }
            Term::TrueIntro => self.out.push("elim.".into()),
            Term::Site(_, id) => return Err(format!("open site {id}: close the certificate first")),
        }
        Ok(())
    }

    fn ctx(&mut self, e: &Ctx) -> R<()> {
        match e {
            Ctx::Var(x) => self.out.push(format!("moxia {}.", self.name(*x)?)),
            Ctx::MuTilde(x, _, c) => self.cut(*x, c)?,
            Ctx::Cons(t, e) => {
                self.out.push("elim.".into());
                self.term(t)?;
                self.ctx(e)?;
            }
            Ctx::ConsFo(u, e) => {
                self.witness(*u)?;
                self.ctx(e)?;
            }
            Ctx::CoLam(x, _, b) | Ctx::Destruct(x, _, b) => {
                self.out.push(format!("elim {}.", self.name(*x)?));
                self.ctx(b)?;
            }
            Ctx::FalseElim => self.out.push("elim.".into()),
            Ctx::Site(_, id) => return Err(format!("open site {id}: close the certificate first")),
        }
        Ok(())
    }
}

/// A Fellowship script that states the certificate's environment and statement and
/// builds its term, ending with `qed.`.
pub fn fellowship_script(text: &str, fallback_origin: Origin) -> R<String> {
    // the script goes to Fellowship: one quantifier per name (D-02)
    print::nested(|| fellowship_script_nested(text, fallback_origin))
}

fn fellowship_script_nested(text: &str, fallback_origin: Origin) -> R<String> {
    let loaded = load(text, fallback_origin)?;
    let (data, mut st, env, header, logic, origin) =
        (loaded.data, loaded.st, loaded.env, loaded.header, loaded.logic, loaded.origin);
    let statement = Statement { env: &env, logic, side: header.side, prop: header.prop, refs: &header.refs };
    let ast = crate::parse_proof_term(&mut st, data.get("term")?, Some(header.side == Side::Left))
        .map_err(|e| format!("proof term: {e:?}"))?;
    let explicit = elaborate(&mut st, &statement, &ast, origin).map_err(|r| format!("not read: {}", code(&r.error)))?;
    let mut steps = Steps { st: &st, out: Vec::new() };
    match &explicit {
        Explicit::Proof(t, _) => steps.term(t)?,
        Explicit::Refutation(e, _) => steps.ctx(e)?,
    }
    let mut out = String::new();
    // Fellowship starts in lj, not minimal (SPEC A.2)
    if logic.classical {
        let _ = writeln!(out, "lk.");
    }
    if logic.minimal {
        let _ = writeln!(out, "minimal.");
    }
    for line in &data.declarations {
        let _ = writeln!(out, "{line}");
    }
    let _ = writeln!(out, "{}", data.get("statement")?);
    for step in steps.out {
        let _ = writeln!(out, "{step}");
    }
    let _ = writeln!(out, "qed.");
    Ok(out)
}
