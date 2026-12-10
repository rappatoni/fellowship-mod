//! Derived connectives (SPEC F.3): `~A` is replaced by `A -> false`.  (`-A`
//! is read as `true - A` by the parser.)

use aida_kernel::{BinOp, Error, Prop, PropId, Store};

pub fn eliminate_negation(st: &mut Store, p: PropId) -> Result<PropId, Error> {
    Ok(match st.prop_node(p)?.clone() {
        Prop::True | Prop::False | Prop::Sym(_) => p,
        Prop::App(q, t) => {
            let q2 = eliminate_negation(st, q)?;
            st.prop(Prop::App(q2, t))?
        }
        Prop::Neg(q) => {
            let q2 = eliminate_negation(st, q)?;
            let f = st.falsity()?;
            st.prop(Prop::Bin(BinOp::Imp, q2, f))?
        }
        Prop::Bin(op, a, b) => {
            let a2 = eliminate_negation(st, a)?;
            let b2 = eliminate_negation(st, b)?;
            st.prop(Prop::Bin(op, a2, b2))?
        }
        Prop::Quant(q, names, s, body) => {
            let b2 = eliminate_negation(st, body)?;
            st.prop(Prop::Quant(q, names, s, b2))?
        }
    })
}
