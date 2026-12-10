//! The audit's tools (close.rs, steps.rs, tptp.rs; kernel/PLAN.md §7): the kernel accepts
//! the closing of every accepted certificate, and the steps and the TPTP problem of a
//! closed certificate are as they should be.
#![allow(clippy::unwrap_used, clippy::expect_used, clippy::panic, clippy::indexing_slicing)]

use aida_elab::cert::check_certificate;
use aida_elab::close::close_certificate;
use aida_elab::root::Origin;
use aida_elab::steps::fellowship_script;
use aida_elab::tptp::tptp_problem;

fn accepted(text: &str) -> bool {
    text.lines().any(|l| l.starts_with("verdict accepted"))
        && !text.lines().any(|l| l.starts_with("fragment ") || l.starts_with("term-verdict "))
}

/// A quantifier over `bool` whose variable is not substituted leaves its symbol unbound in
/// a site's proposition (D-07, the G2 notice): such a closing cannot be stated.
fn bool_quantifier(text: &str) -> bool {
    text.lines().any(|l| l.starts_with("statement ") && l.contains(":bool"))
}

fn closings(folder: &str, origin: Origin) -> (usize, usize) {
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join(folder);
    let (mut closed, mut skipped) = (0, 0);
    for entry in std::fs::read_dir(root).unwrap() {
        let path = entry.unwrap().path();
        if path.extension().is_none_or(|e| e != "cert") {
            continue;
        }
        let text = std::fs::read_to_string(&path).unwrap();
        if !accepted(&text) || check_certificate(&text, origin).is_err() {
            continue;
        }
        let checked = close_certificate(&text, origin).and_then(|c| check_certificate(&c, Origin::Caller));
        match checked {
            Ok(verdict) => {
                assert_eq!(verdict, "accepted strict", "{}", path.display());
                closed += 1;
            }
            Err(_) if bool_quantifier(&text) => skipped += 1,
            Err(e) => panic!("{}: {e}", path.display()),
        }
    }
    (closed, skipped)
}

#[test]
fn the_kernel_accepts_every_closing_of_the_reviewers_certificates() {
    let (closed, _) = closings("../../tests/adversarial/terms", Origin::Caller);
    assert!(closed >= 25, "{closed}");
}

#[test]
fn the_kernel_accepts_every_closing_of_the_committed_corpus() {
    let (closed, skipped) = closings("../../corpus/certs", Origin::Fellowship);
    // 670 at plan item 37 (2026-12-09): the kernel refuses the environments of 22
    // certificates by the author's decisions (D-05, D-06, D-08, D-20), among them the two
    // with a bool quantifier that used to be skipped; check_corpus.py lists all 22.
    // 669 since D-01 (identity up to bound names): 6ab04fc0a3ae0e2f's recorded refusal of its
    // sent term is a decided divergence (corpus/decided-divergences.txt), not read here.
    assert!(closed >= 669 && skipped == 0, "{closed} closed, {skipped} skipped");
}

#[test]
fn a_closed_certificate_has_steps_and_a_problem() {
    let text = "aida-certificate 1\nid t\nlogic lk full\ndeclare N : type.\ndeclare P : N -> bool.\n\
                declare c : N.\ndeny d : (P[c]).\nstatement theorem t : (exists x:N, P[x] -> P[c]).\nside proof\n\
                term (c,?1)\nverdict accepted\nsite 1 obligation right : hyps  ; ccls  ; vars  ; P c->P c\n";
    check_certificate(text, Origin::Caller).unwrap();
    let closed = close_certificate(text, Origin::Caller).unwrap();
    assert!(closed.contains("declare site_1 : (P[c]->P[c])."), "{closed}");
    assert!(closed.contains("declare den_d : (P[c]->false)."), "{closed}");
    assert_eq!(check_certificate(&closed, Origin::Caller).unwrap(), "accepted strict");
    let steps = fellowship_script(&closed, Origin::Caller).unwrap();
    assert!(steps.starts_with("lk.\n") && steps.contains("elim [c].") && steps.ends_with("qed.\n"), "{steps}");
    let problem = tptp_problem(&closed, Origin::Caller, false).unwrap();
    assert!(problem.contains("tff(s_N_type, type, s_N: $tType)."), "{problem}");
    assert!(problem.contains("tff(p_P_type, type, p_P: s_N > $o)."), "{problem}");
    assert!(problem.contains("tff(statement, conjecture, (? [X1_x: s_N] : (p_P(X1_x) => p_P(f_c))))."), "{problem}");
    let axioms = tptp_problem(&closed, Origin::Caller, true).unwrap();
    assert!(!axioms.contains("conjecture"));
}
