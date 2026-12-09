//! The instance of a quantifier as the kernel takes it and as Fellowship takes it, for the
//! comparison of the two (G5 review, condition 3): a difference at an `elim` step is filed under
//! D-16 or D-21 only if the kernel's new goal is the kernel's instance of Fellowship's goal before
//! the step, and Fellowship's new goal is Fellowship's.
//!
//! - The kernel: `inst(Q n,ns:S, B; u) = (Q ns:S, B)[n:=u]` with the kernel's substitution
//!   (SPEC A.3; `aida_kernel::inst`).
//! - Fellowship: `Q ns:S, B[n:=u]`, the remaining names bound again around the substituted body,
//!   capturing a name of `u` (D-16; `B[n:=u]` alone for one name), with Fellowship's substitution,
//!   whose renamed binder avoids the substituted name, the names of `u` and the free names of the
//!   body, but not the quantifier's own names (D-21).
//!
//! Not used by the checker. AI-written (Claude Opus 5.5); GPL-3.0-only.

use aida_kernel::{fresh_variant, inst, term_subst, Error, FoTerm, Name, Prop, PropId, Store, TermId};

use crate::lexer::Mode;
use crate::parser::{parse_foterm, parse_prop};
use crate::print;

/// Fellowship's substitution `p[n:=u]` (SPEC A.3 before D-21).
fn subst(st: &mut Store, p: PropId, n: Name, u: TermId) -> Result<PropId, Error> {
    match st.prop_node(p)?.clone() {
        Prop::True | Prop::False => Ok(p),
        Prop::Sym(m) => {
            if m == n {
                Err(Error::PredicateVariable(n))
            } else {
                Ok(p)
            }
        }
        Prop::App(q, t) => {
            let q2 = subst(st, q, n, u)?;
            let t2 = term_subst(st, t, n, u)?;
            st.prop(Prop::App(q2, t2))
        }
        Prop::Neg(q) => {
            let q2 = subst(st, q, n, u)?;
            st.prop(Prop::Neg(q2))
        }
        Prop::Bin(op, a, b) => {
            let a2 = subst(st, a, n, u)?;
            let b2 = subst(st, b, n, u)?;
            st.prop(Prop::Bin(op, a2, b2))
        }
        Prop::Quant(q, names, s, body) => {
            if names.contains(&n) || !st.free_names(body)?.contains(&n) {
                return Ok(p);
            }
            let captured = st.names_of_term(u)?.to_vec();
            let mut taken = vec![n];
            taken.extend_from_slice(&captured);
            taken.extend_from_slice(st.free_names(body)?);
            let mut renamed = Vec::with_capacity(names.len());
            let mut b = body;
            for m in names {
                if captured.contains(&m) {
                    let m2 = fresh_variant(st, m, &taken)?;
                    taken.push(m2);
                    let to = st.term(FoTerm::Sym(m2))?;
                    b = subst(st, b, m, to)?;
                    renamed.push(m2);
                } else {
                    renamed.push(m);
                }
            }
            let b2 = subst(st, b, n, u)?;
            st.prop(Prop::Quant(q, renamed, s, b2))
        }
    }
}

/// Fellowship's instance of a quantifier (module comment), `None` when `p` is not one.
fn fellowship_inst(st: &mut Store, p: PropId, u: TermId) -> Result<Option<PropId>, Error> {
    let Prop::Quant(q, names, s, body) = st.prop_node(p)?.clone() else {
        return Ok(None);
    };
    let Some((&n, rest)) = names.split_first() else {
        return Err(Error::Corrupt("a quantifier without names"));
    };
    let b = subst(st, body, n, u)?;
    if rest.is_empty() {
        Ok(Some(b))
    } else {
        st.prop(Prop::Quant(q, rest.to_vec(), s, b)).map(Some)
    }
}

/// Both instances of the printed proposition `prop` for the printed term `witness`, printed as
/// Fellowship prints them: `(kernel, fellowship)`; `None` when `prop` is not a quantifier.
pub fn instances(prop: &str, witness: &str) -> Result<Option<(String, String)>, String> {
    // Fellowship's reading: a quantifier over several names is one node (before D-02)
    let mut st = Store::fellowship_reading();
    let p = parse_prop(&mut st, prop, Mode::Printed).map_err(|e| format!("{e:?}"))?;
    let u = parse_foterm(&mut st, witness, Mode::Printed).map_err(|e| format!("{e:?}"))?;
    let k = inst(&mut st, p, u).map_err(|e| format!("{e:?}"))?;
    let f = fellowship_inst(&mut st, p, u).map_err(|e| format!("{e:?}"))?;
    match (k, f) {
        (Some(k), Some(f)) => Ok(Some((
            print::prop(&st, k).map_err(|e| format!("{e:?}"))?,
            print::prop(&st, f).map_err(|e| format!("{e:?}"))?,
        ))),
        _ => Ok(None),
    }
}

#[cfg(test)]
mod tests {
    use super::instances;

    #[test]
    fn the_divergences_examples() -> Result<(), String> {
        // D-16: Fellowship captures the remaining binder
        assert_eq!(
            instances("forall x,x:N,P x->P x", "c")?,
            Some(("forall x:N,P x->P x".to_owned(), "forall x:N,P c->P c".to_owned()))
        );
        assert_eq!(
            instances("forall a,x:N,R a x", "x")?,
            Some(("forall x2:N,R x x2".to_owned(), "forall x:N,R x x".to_owned()))
        );
        // D-21: Fellowship's renamed binder may take another name of its quantifier
        assert_eq!(
            instances("forall e:N,forall a,a2:N,R a e", "a")?,
            Some(("forall a3,a2:N,R a3 a".to_owned(), "forall a2,a2:N,R a2 a".to_owned()))
        );
        // one name and no capture: the same
        assert_eq!(instances("exists x:N,P x", "f c")?, Some(("P (f c)".to_owned(), "P (f c)".to_owned())));
        assert_eq!(instances("P c", "c")?, None);
        Ok(())
    }
}
