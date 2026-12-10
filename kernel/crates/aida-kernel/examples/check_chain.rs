//! M3 growth fixture. Both branches of each cut check the preceding chain.
//! With --script K, print the same closed proof as Fellowship steps.
use std::hint::black_box;
use std::time::Instant;

use aida_kernel::{check_statement, Body, Cmd, Ctx, Env, Error, Logic, Name, Prop, PropId, Sort, Store, Term};

fn chain(st: &mut Store, a: PropId, ax: Name, affine: Name, k: u32) -> Result<(Term, usize), Error> {
    if k == 0 {
        return Ok((Term::Var(ax), 1));
    }
    let (sub, n) = chain(st, a, ax, affine, k - 1)?;
    let name = st.name(&format!("k{k}"))?;
    let ctx = Ctx::MuTilde(affine, a, Box::new(Cmd { term: sub.clone(), formula: a, ctx: Ctx::Var(name) }));
    Ok((Term::Mu(name, a, Box::new(Cmd { term: sub, formula: a, ctx })), 2 * n + 3))
}

fn script(k: u32) {
    if k == 0 {
        println!("axiom a.");
        return;
    }
    println!("cut (A) k{k}.");
    script(k - 1);
    println!("cut (A) _.");
    script(k - 1);
    println!("axiom k{k}.");
}

fn main() -> Result<(), String> {
    if let Some(k) = std::env::args().skip_while(|arg| arg != "--script").nth(1) {
        let k: u32 = k.parse().map_err(|_| "invalid chain depth")?;
        if k > 12 {
            return Err("fixture depth must be at most 12".into());
        }
        println!("lk.\ndeclare A : bool.\ndeclare a : (A).\ntheorem chain : (A).");
        script(k);
        println!("qed.");
        return Ok(());
    }
    let mut st = Store::new();
    let mut env = Env::new();
    let fail = |e: Error| format!("{e:?}");
    let name = st.name("A").map_err(fail)?;
    let ax = st.name("a").map_err(fail)?;
    let affine = st.name("_").map_err(fail)?;
    let boolean = st.sort(Sort::Prop).map_err(fail)?;
    env.declare_sorts(&mut st, &[name], boolean).map_err(fail)?;
    let a = st.prop(Prop::Sym(name)).map_err(fail)?;
    env.declare_axiom(&mut st, ax, a).map_err(fail)?;
    let logic = Logic { classical: true, minimal: false };
    println!("k nodes checks sample ns_per_node");
    for k in 4..=9 {
        let (term, n) = chain(&mut st, a, ax, affine, k).map_err(fail)?;
        let repeats = 2_000_000 / n;
        for sample in 0..=5 {
            let start = Instant::now();
            for _ in 0..repeats {
                let sites = check_statement(&mut st, &env, logic, a, &[], Body::Proof(black_box(&term)), Vec::new())
                    .map_err(|r| format!("{r:?}"))?;
                if !sites.is_empty() {
                    return Err("expected a closed proof".into());
                }
            }
            if sample > 0 {
                println!("{k} {n} {repeats} {sample} {:.3}", start.elapsed().as_nanos() as f64 / (n * repeats) as f64);
            }
        }
    }
    Ok(())
}
