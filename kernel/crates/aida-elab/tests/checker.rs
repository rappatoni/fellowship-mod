//! Regression and reference-free checks through the text reader and the trusted checker.
use aida_elab::cert::check_certificate;
use aida_elab::root::Origin;

fn certificate(env: &str, statement: &str, side: &str, term: &str, expected: &str) -> String {
    format!("aida-certificate 1\nid test\nlogic lk full\n{env}\nstatement {statement}\nside {side}\nterm {term}\nverdict {expected}\n")
}

#[test]
fn recorded_and_supplied_roots_have_different_scopes() -> Result<(), String> {
    for (env, statement, side, term, path) in [
        (
            "deny thesis : (A).",
            "theorem t : (A -> false).",
            "proof",
            r";:thesis:A->false.<\h:A.;:_:false.<h:A:thesis>:A->false:thesis>",
            "1.1.2",
        ),
        (
            "declare thesis : (A).",
            "antitheorem t : (A -> false).",
            "refutation",
            ";:'thesis:A->false.<thesis:A->false:thesis*_F_>",
            "2.1",
        ),
    ] {
        let env = format!("declare A : bool.\n{env}");
        let recorded = certificate(&env, statement, side, term, "accepted strict");
        check_certificate(&recorded, Origin::Fellowship)?;
        let caller = certificate(&env, statement, side, term, &format!("refused Not_trivial at {path}"));
        check_certificate(&caller, Origin::Caller)?;
        let sent = format!("{recorded}sent-term-kernel {term}\nsent-verdict refused Not_trivial at {path}\n");
        check_certificate(&sent, Origin::Fellowship)?;
    }
    Ok(())
}

#[test]
fn recorded_wrapper_is_verified_before_peeling() -> Result<(), String> {
    for term in [";:k:A.<?1:A:k>", ";:thesis:B.<?1:A:thesis>", ";:thesis:A.<?1:B:thesis>", ";:thesis:A.<?1:A:k>"] {
        let cert = certificate(
            "declare A, B : bool.",
            "theorem t : (A).",
            "proof",
            term,
            "refused Invalid_statement_wrapper at root",
        );
        check_certificate(&cert, Origin::Fellowship)?;
    }
    Ok(())
}

#[test]
fn omitted_cut_uses_forced_leaf_before_synthesis() -> Result<(), String> {
    let env =
        "declare N : type.\ndeclare P : N -> bool.\ndeclare a : (forall z:N, P [z]).\ndeny d : (forall z:N, P [z]).";
    // The context leaf forces the literal binder z. Synthesising from the proof would choose x.
    let term = r";:k:true.<\x:N.;:j:P x.<a:forall z:N,P z:x*j>::d>";
    let c = certificate(env, "theorem t : (true).", "proof", term, "accepted strict");
    check_certificate(&c, Origin::Caller)?;
    let c = certificate(
        "declare A : bool.",
        "theorem t : (A).",
        "proof",
        ";:k:A.<?1::2?>",
        "refused cut_formula_unknown at root",
    );
    check_certificate(&c, Origin::Caller)?;
    Ok(())
}

#[test]
fn proof_variable_renaming_and_unused_declarations_preserve_verdict() -> Result<(), String> {
    for (name, env) in [("x", "declare A : bool."), ("renamed", "declare A, Fresh : bool.\ndeclare unused : (Fresh).")]
    {
        let term = format!(r";:thesis:A->A.<\{name}:A.{name}:A->A:thesis>");
        let c = certificate(env, "theorem t : (A -> A).", "proof", &term, "accepted strict");
        check_certificate(&c, Origin::Fellowship)?;
    }
    Ok(())
}

#[test]
fn an_outside_marker_cannot_hide_an_accepted_proof() {
    let c = certificate("", "theorem t : (true).", "proof", "_T_", "refused Outside_fragment");
    assert!(check_certificate(&c, Origin::Caller).is_err());
    let c = certificate("", "theorem t : (true).", "proof", "_T_", "accepted strict");
    assert!(check_certificate(&(c + "fragment outside conjunction at step 1\n"), Origin::Caller).is_err());
}

#[test]
fn printing_parsing_and_rechecking_an_inferred_cut() -> Result<(), String> {
    use aida_elab::{
        elaborate::{self, Explicit, Statement},
        parse_proof_term, print, Commands,
    };
    use aida_kernel::{check_statement, Body, Env, Logic, Side, Store};
    let mut store = Store::new();
    let env = Env::new();
    let prop = store.truth().map_err(|e| format!("{e:?}"))?;
    let logic = Logic { classical: true, minimal: false };
    let statement = Statement { env: &env, logic, side: Side::Right, prop, refs: &[] };
    let raw = ";:k:true.<_T_::k>";
    let parsed = parse_proof_term(&mut store, raw, Some(false)).map_err(|e| format!("{e:?}"))?;
    let text = print::proof_term(&store, &parsed, Commands::Kernel).map_err(|e| format!("{e:?}"))?;
    let roundtrip = parse_proof_term(&mut store, &text, Some(false)).map_err(|e| format!("{e:?}"))?;
    assert_eq!(parsed, roundtrip);
    let explicit =
        elaborate::elaborate(&mut store, &statement, &roundtrip, Origin::Caller).map_err(|e| format!("{e:?}"))?;
    let Explicit::Proof(t, path) = explicit else { return Err("expected proof".into()) };
    let checked =
        check_statement(&mut store, &env, logic, prop, &[], Body::Proof(&t), path).map_err(|e| format!("{e:?}"))?;
    assert!(checked.is_empty());
    assert_eq!(
        checked,
        elaborate::check(&mut store, &statement, &parsed, Origin::Caller).map_err(|e| format!("{e:?}"))?
    );
    Ok(())
}

#[test]
fn every_reviewers_certificate_runs_through_the_checker() -> Result<(), String> {
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/adversarial/terms");
    let listed = std::fs::read_to_string(
        std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/superseded-by-decision.txt"),
    )
    .map_err(|e| e.to_string())?;
    let superseded: Vec<(&str, &str, &str)> = listed
        .lines()
        .filter(|l| !l.trim().is_empty() && !l.starts_with('#'))
        .filter_map(|l| match l.split_whitespace().collect::<Vec<_>>().as_slice() {
            [name, d, "refused", code, ..] => Some((*name, *d, *code)),
            [name, d, "accepted", "strict", ..] => Some((*name, *d, "accepted strict")),
            _ => None,
        })
        .collect();
    let mut count = 0;
    for entry in std::fs::read_dir(root).map_err(|e| e.to_string())? {
        let path = entry.map_err(|e| e.to_string())?.path();
        if path.extension().is_some_and(|ext| ext == "cert") {
            let text = std::fs::read_to_string(&path).map_err(|e| e.to_string())?;
            let name = path.file_name().and_then(|n| n.to_str()).unwrap_or("");
            let listed_here = superseded.iter().find(|(n, _, _)| *n == name);
            // a superseded certificate is checked against its listed verdict, not its own
            let text = match listed_here {
                Some((_, _, "accepted strict")) => text.lines().map(|l| if l.starts_with("verdict ") { "verdict accepted strict" } else { l })
                    .collect::<Vec<_>>().join("\n"),
                _ => text,
            };
            match (check_certificate(&text, Origin::Caller), listed_here) {
                (Ok(_), None) => {}
                (Err(e), None) => return Err(format!("{}: {e}", path.display())),
                // superseded by a decision of the author: refused with the listed code instead
                (Err(e), Some((_, _, code))) if e.starts_with(&format!("{code} (")) => {}
                (Ok(v), Some((_, _, "accepted strict"))) if v == "accepted strict" => {}
                (r, Some((_, d, code))) => return Err(format!("{name}: {d} expects {code}, got {r:?}")),
            }
            count += 1;
        }
    }
    assert!(count >= 18);
    assert_eq!(superseded.len(), 4);
    Ok(())
}

/// The committed corpus (G2 review, condition 1; plan item 19): every certificate of
/// `kernel/corpus/certs`, as recorded from Fellowship, agrees with the checker or is one
/// of the listed divergences or outside the fragment, from its own lines only (the
/// supplementary fields are written into the certificates by `trace_to_cert.py`).  The
/// mutation run executes this test, so the corpus counts against wrong checkers.
#[test]
fn every_committed_corpus_certificate_runs_through_the_checker() -> Result<(), String> {
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../corpus/certs");
    let (mut count, mut divergences, mut outside, mut environment, mut sent_decided) = (0, 0, 0, 0, 0);
    let listed = std::fs::read_to_string(
        std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../corpus/decided-divergences.txt"),
    )
    .map_err(|e| e.to_string())?;
    let decided: Vec<(&str, String)> = listed
        .lines()
        .filter(|l| !l.trim().is_empty() && !l.starts_with('#'))
        .filter_map(|l| {
            let mut it = l.split_whitespace();
            let id = it.next()?;
            Some((id, it.collect::<Vec<_>>().join(" ")))
        })
        .collect();
    // The codes with which the kernel refuses an environment Fellowship accepted, by the
    // author's decisions of plan item 37 (D-08, D-06, D-05, D-20).  check_corpus.py derives
    // each such divergence from the certificate's lines independently and has the kernel
    // confirm the code; here they are counted.
    const DECIDED: [&str; 4] = ["Name_clash (", "Affine_declared (", "Not_a_sort (", "Predicate_variable ("];
    for entry in std::fs::read_dir(root).map_err(|e| e.to_string())? {
        let path = entry.map_err(|e| e.to_string())?.path();
        if path.extension().is_some_and(|ext| ext == "cert") {
            let mut text = std::fs::read_to_string(&path).map_err(|e| e.to_string())?;
            let stem = path.file_stem().and_then(|n| n.to_str()).unwrap_or("");
            if let Some((_, field)) = decided.iter().find(|(id, _)| *id == stem) {
                text = format!("{}\n{field}\n", text.trim_end());
                sent_decided += 1;
            }
            count += 1;
            let verdict = match check_certificate(&text, Origin::Fellowship) {
                Ok(v) => v,
                Err(e) if DECIDED.iter().any(|c| e.starts_with(c)) => {
                    environment += 1;
                    continue;
                }
                Err(e) => return Err(format!("{}: {e}", path.display())),
            };
            if verdict.ends_with(" at the environment") {
                environment += 1;
                continue;
            }
            divergences += usize::from(verdict.contains(", divergence "));
            outside += usize::from(verdict.starts_with("outside"));
        }
    }
    // the subset of 3a03e1b's corpus regenerated after G2: 703 attempts, 8 outside the
    // fragment; since plan item 37 the environments of 22 are refused (D-05, D-06, D-08,
    // D-20), two of the 12 listed divergences among them, so 10 remain; with the sent term of D-01, 11
    // (kernel/tools/check_corpus.py reports the same)
    assert!(count >= 700, "{count} certificates");
    assert_eq!((divergences, outside, environment), (11, 8, 22));
    // D-01 (plan item 37): one sent term Fellowship refused is accepted (decided-divergences.txt)
    assert_eq!(sent_decided, decided.len());
    Ok(())
}
