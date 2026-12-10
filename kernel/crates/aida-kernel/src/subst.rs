//! Fellowship's substitution, and the instance of a quantifier (SPEC A.3).

use crate::error::Error;
use crate::store::{FoTerm, Name, Prop, PropId, Store, TermId};

/// `t[n:=u]` on a first-order term.
pub fn term_subst(st: &mut Store, t: TermId, n: Name, u: TermId) -> Result<TermId, Error> {
    match st.term_node(t)?.clone() {
        FoTerm::Sym(m) => Ok(if m == n { u } else { t }),
        FoTerm::App(a, b) => {
            let a2 = term_subst(st, a, n, u)?;
            let b2 = term_subst(st, b, n, u)?;
            if a2 == a && b2 == b {
                Ok(t)
            } else {
                st.term(FoTerm::App(a2, b2))
            }
        }
    }
}

/// The first of `base`, `base2`, `base3`, ... that is not in `taken`.
pub fn fresh_variant(st: &mut Store, base: Name, taken: &[Name]) -> Result<Name, Error> {
    if !taken.contains(&base) {
        return Ok(base);
    }
    let text = st.text(base)?.to_owned();
    let mut k: u64 = 2;
    loop {
        let candidate = st.name(&format!("{text}{k}"))?;
        if !taken.contains(&candidate) {
            return Ok(candidate);
        }
        k = k.checked_add(1).ok_or(Error::Corrupt("fresh name"))?;
    }
}

/// `p[n:=u]`, Fellowship's substitution (SPEC A.3): it stops at a
/// quantifier that binds `n` or under which `n` is not free; a quantifier
/// binding a name of `u` is renamed first, to a name that is also none of the
/// quantifier's own (D-21).  Substituting into a propositional symbol named
/// `n` is refused (D-07).
pub fn subst(st: &mut Store, p: PropId, n: Name, u: TermId) -> Result<PropId, Error> {
    if let Some(r) = st.subst_memo.get(&(p, n, u)) {
        return r.clone();
    }
    let r = subst_uncached(st, p, n, u);
    st.subst_memo.insert((p, n, u), r.clone());
    r
}

fn subst_uncached(st: &mut Store, p: PropId, n: Name, u: TermId) -> Result<PropId, Error> {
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
            // the quantifier's own names too, used in the body or not (D-21)
            taken.extend_from_slice(&names);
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

/// `inst(Q n,ns:S, B; u)`: the instance of a quantifier for its first name
/// (SPEC A.3, amendment 7): `(Q ns:S, B)[n:=u]` when other names remain,
/// `B[n:=u]` otherwise.  `None` when `p` is not a quantifier.
pub fn inst(st: &mut Store, p: PropId, u: TermId) -> Result<Option<PropId>, Error> {
    let Prop::Quant(q, names, s, body) = st.prop_node(p)?.clone() else {
        return Ok(None);
    };
    let Some((&n, rest)) = names.split_first() else {
        return Err(Error::Corrupt("a quantifier without names"));
    };
    let target = if rest.is_empty() { body } else { st.prop(Prop::Quant(q, rest.to_vec(), s, body))? };
    subst(st, target, n, u).map(Some)
}
