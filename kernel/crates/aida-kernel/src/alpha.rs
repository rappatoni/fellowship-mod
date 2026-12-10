//! `A ≡ B`: equality up to the names of bound variables (SPEC A.3), as the
//! wrapper's canonical form has it: a quantifier's names are numbered by
//! binding depth in order, so a repeated name shadows, as nested binders do.
//! Every name a quantifier binds is compared by its binding, first-order
//! names and propositional symbols (heads of applications) alike.

use crate::error::Error;
use crate::store::{FoTerm, Name, Prop, PropId, Store, TermId};

struct Envs {
    left: Vec<(Name, usize)>,
    right: Vec<(Name, usize)>,
    depth: usize,
}

fn level(env: &[(Name, usize)], n: Name) -> Option<usize> {
    env.iter().rev().find(|(m, _)| *m == n).map(|&(_, l)| l)
}

fn terms(st: &Store, a: TermId, b: TermId, e: &Envs) -> Result<bool, Error> {
    Ok(match (st.term_node(a)?, st.term_node(b)?) {
        (FoTerm::Sym(x), FoTerm::Sym(y)) => match (level(&e.left, *x), level(&e.right, *y)) {
            (Some(i), Some(j)) => i == j,
            (None, None) => x == y,
            _ => false,
        },
        (FoTerm::App(f, u), FoTerm::App(g, v)) => terms(st, *f, *g, e)? && terms(st, *u, *v, e)?,
        _ => false,
    })
}

fn props(st: &Store, a: PropId, b: PropId, e: &mut Envs) -> Result<bool, Error> {
    if a == b && e.left.is_empty() && e.right.is_empty() {
        return Ok(true);
    }
    Ok(match (st.prop_node(a)?, st.prop_node(b)?) {
        (Prop::True, Prop::True) | (Prop::False, Prop::False) => true,
        // a propositional symbol or an application's head bound by a quantifier
        // (sort ending in bool) is compared by its binding, as a first-order name
        (Prop::Sym(x), Prop::Sym(y)) => match (level(&e.left, *x), level(&e.right, *y)) {
            (Some(i), Some(j)) => i == j,
            (None, None) => x == y,
            _ => false,
        },
        (Prop::App(p, u), Prop::App(q, v)) => props(st, *p, *q, e)? && terms(st, *u, *v, e)?,
        (Prop::Neg(p), Prop::Neg(q)) => props(st, *p, *q, e)?,
        (Prop::Bin(o1, p1, q1), Prop::Bin(o2, p2, q2)) => {
            o1 == o2 && props(st, *p1, *p2, e)? && props(st, *q1, *q2, e)?
        }
        (Prop::Quant(k1, n1, s1, b1), Prop::Quant(k2, n2, s2, b2)) => {
            if k1 != k2 || s1 != s2 || n1.len() != n2.len() {
                return Ok(false);
            }
            let (left, right, depth) = (e.left.len(), e.right.len(), e.depth);
            for (i, (x, y)) in n1.iter().zip(n2.iter()).enumerate() {
                e.left.push((*x, depth + i));
                e.right.push((*y, depth + i));
            }
            e.depth += n1.len();
            let r = props(st, *b1, *b2, e);
            e.left.truncate(left);
            e.right.truncate(right);
            e.depth = depth;
            r?
        }
        _ => false,
    })
}

/// `a ≡ b`.
pub fn alpha_eq(st: &Store, a: PropId, b: PropId) -> Result<bool, Error> {
    props(st, a, b, &mut Envs { left: Vec::new(), right: Vec::new(), depth: 0 })
}

#[cfg(test)]
mod tests {
    //! A quantifier over several names exists only in Fellowship's reading
    //! (`Store::fellowship_reading`, D-02); each name is numbered by its place.
    use super::alpha_eq;
    use crate::error::Error;
    use crate::store::{FoTerm, Prop, PropId, Quantifier, Sort, Store};

    /// `forall z:N, forall x,y:N, P <body>`, `body` naming one of z, x, y.
    fn nested(st: &mut Store, z: &str, x: &str, y: &str, body: &str) -> Result<PropId, Error> {
        let n = st.name("N")?;
        let sort = st.sort(Sort::Sym(n))?;
        let p = st.name("P")?;
        let head = st.prop(Prop::Sym(p))?;
        let arg = st.name(body)?;
        let t = st.term(FoTerm::Sym(arg))?;
        let app = st.prop(Prop::App(head, t))?;
        let (z, x, y) = (st.name(z)?, st.name(x)?, st.name(y)?);
        let inner = st.prop(Prop::Quant(Quantifier::Forall, vec![x, y], sort, app))?;
        st.prop(Prop::Quant(Quantifier::Forall, vec![z], sort, inner))
    }

    #[test]
    fn several_names_are_numbered_by_their_place() -> Result<(), Error> {
        let mut st = Store::fellowship_reading();
        let a = nested(&mut st, "z", "x", "y", "y")?;
        let same = nested(&mut st, "z", "a", "b", "b")?;
        let first = nested(&mut st, "z", "a", "b", "a")?;
        let outer = nested(&mut st, "z", "a", "b", "z")?;
        assert!(alpha_eq(&st, a, same)?);
        assert!(!alpha_eq(&st, a, first)?);
        assert!(!alpha_eq(&st, a, outer)?);
        Ok(())
    }
}
