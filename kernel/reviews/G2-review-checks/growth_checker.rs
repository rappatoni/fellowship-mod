//! Reviewer's growth check of the checker alone (gate G2): explicit terms built in memory, three
//! shapes with n binders in scope, checked by `check_statement`; ns per node, five samples.
use std::time::Instant;

use aida_kernel::{
    check_statement, Body, BinOp, Cmd, Ctx, Env, Error, FoTerm, Logic, Prop, PropId, Quantifier, Sort, Store, Term,
};

fn run() -> Result<(), Error> {
    let logic = Logic { classical: true, minimal: false };
    println!("shape n nodes sample ns_per_node");
    for shape in ["lam", "cut", "fo"] {
        for n in [5_000u32, 10_000, 20_000, 40_000, 80_000, 160_000] {
            let mut st = Store::new();
            let mut env = Env::new();
            let boolean = st.sort(Sort::Prop)?;
            let set = st.sort(Sort::Set)?;
            let (na, nn, np, nax) = (st.name("A")?, st.name("N")?, st.name("P")?, st.name("ax")?);
            env.declare_sorts(&mut st, &[na], boolean)?;
            env.declare_sorts(&mut st, &[nn], set)?;
            let sn = st.sort(Sort::Sym(nn))?;
            let pred = st.sort(Sort::Arr(sn, boolean))?;
            env.declare_sorts(&mut st, &[np], pred)?;
            let a = st.prop(Prop::Sym(na))?;
            let p = st.prop(Prop::Sym(np))?;
            let (goal, term, nodes): (PropId, Term, u32) = match shape {
                "lam" => {
                    let mut goal = a;
                    let mut t = Term::Var(st.name("x1")?);
                    for i in (1..=n).rev() {
                        goal = st.prop(Prop::Bin(BinOp::Imp, a, goal))?;
                        t = Term::Lam(st.name(&format!("x{i}"))?, a, Box::new(t));
                    }
                    (goal, t, n + 1)
                }
                "cut" => {
                    env.declare_axiom(&mut st, nax, a)?;
                    let mut t = Term::Var(nax);
                    for i in (1..=n).rev() {
                        let k = st.name(&format!("k{i}"))?;
                        t = Term::Mu(k, a, Box::new(Cmd { term: t, formula: a, ctx: Ctx::Var(k) }));
                    }
                    (a, t, 2 * n + 1)
                }
                _ => {
                    let y = st.name("y")?;
                    let ty = st.term(FoTerm::Sym(y))?;
                    let py = st.prop(Prop::App(p, ty))?;
                    let all = st.prop(Prop::Quant(Quantifier::Forall, vec![y], sn, py))?;
                    env.declare_axiom(&mut st, nax, all)?;
                    let x1 = st.name("x1")?;
                    let tx1 = st.term(FoTerm::Sym(x1))?;
                    let mut goal = st.prop(Prop::App(p, tx1))?;
                    let y1 = st.name("y1")?;
                    let ty1 = st.term(FoTerm::Sym(y1))?;
                    let py1 = st.prop(Prop::App(p, ty1))?;
                    let k = st.name("k")?;
                    let cmd = Cmd { term: Term::Var(nax), formula: all, ctx: Ctx::ConsFo(ty1, Box::new(Ctx::Var(k))) };
                    let mut t = Term::Mu(k, py1, Box::new(cmd));
                    for i in (1..=n).rev() {
                        let x = st.name(&format!("x{i}"))?;
                        goal = st.prop(Prop::Quant(Quantifier::Forall, vec![x], sn, goal))?;
                        t = Term::LamFo(st.name(&format!("y{i}"))?, sn, Box::new(t));
                    }
                    (goal, t, n + 4)
                }
            };
            for sample in 0..=5 {
                let start = Instant::now();
                let sites = check_statement(&mut st, &env, logic, goal, &[], Body::Proof(&term), Vec::new())
                    .map_err(|r| r.error)?;
                let ns = start.elapsed().as_nanos() as f64 / f64::from(nodes);
                if !sites.is_empty() {
                    return Err(Error::Corrupt("sites"));
                }
                if sample > 0 {
                    println!("{shape} {n} {nodes} {sample} {ns:.1}");
                }
            }
            std::mem::forget(term); // a deep term: dropping it recurses
        }
    }
    Ok(())
}

fn main() {
    let worker = std::thread::Builder::new().stack_size(4 << 30).spawn(run);
    match worker.map(std::thread::JoinHandle::join) {
        Ok(Ok(Ok(()))) => {}
        other => eprintln!("failed: {other:?}"),
    }
}
