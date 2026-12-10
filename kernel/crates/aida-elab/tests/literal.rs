//! The certificate the audit hands to Fellowship (literal.rs; kernel/reviews/P37-review.md,
//! condition 2): one quantifier per name, every leaf and annotation literal, the kernel's verdict
//! and sites unchanged.  AI-written (Claude Opus 5.5).
#![allow(clippy::unwrap_used, clippy::expect_used, clippy::panic, clippy::indexing_slicing)]

use aida_elab::cert::{check_certificate, check_direct};
use aida_elab::literal::{fellowship_certificate, UNEXPANDABLE};
use aida_elab::root::Origin;

const DECLS: &str = "declare N : type.\ndeclare P : N->bool.\ndeclare Q : bool.\n";

fn cert(decls: &str, statement: &str, side: &str, term: &str) -> String {
    format!(
        "aida-certificate 1\nid t\nlogic lj minimal\n{DECLS}{decls}\nstatement {statement}\nside {side}\n\
         term-origin caller\nterm {term}\nverdict accepted strict\n"
    )
}

fn term_of(text: &str) -> &str {
    text.lines().find_map(|l| l.strip_prefix("term ")).unwrap()
}

/// A quantifier printed over several names: `forall x,` or `exists x,`.
fn merged(text: &str) -> bool {
    ["forall ", "exists "].iter().any(|q| {
        text.match_indices(q).any(|(i, _)| {
            let rest = &text[i + q.len()..];
            let name: String = rest.chars().take_while(|c| c.is_alphanumeric() || *c == '_' || *c == '\'').collect();
            rest[name.len()..].starts_with(',')
        })
    })
}

fn rewritten(text: &str) -> String {
    let out = fellowship_certificate(text, Origin::Caller).unwrap();
    assert_eq!(check_direct(&out).unwrap().0, "accepted strict", "{out}");
    assert!(!merged(&out), "{out}");
    out
}

#[test]
fn a_renamed_universal_leaf_is_spelled_out() {
    let c = cert("declare ax : (forall x:N,P[x]).", "theorem t : (forall y:N,P[y]).", "proof", "ax");
    let out = rewritten(&c);
    assert_eq!(term_of(&out), "\\etav1:N.;:etac2:P etav1.<ax:forall x:N,P x:etav1*;:'etah3:P etav1.<etah3:P etav1:etac2>>");
}

#[test]
fn a_renamed_existential_and_implication_are_spelled_out() {
    let c = cert("declare ax : (exists x:N,P[x]).", "theorem t : (exists y:N,P[y]).", "proof", "ax");
    assert!(term_of(&rewritten(&c)).contains("(etaw1:N)."));
    let c = cert("declare ax : ((forall x:N,P[x])->Q).", "theorem t : ((forall y:N,P[y])->Q).", "proof", "ax");
    assert!(term_of(&rewritten(&c)).starts_with("\\etah1:forall y:N,P y."));
}

#[test]
fn a_renamed_denial_on_the_refutation_side_is_spelled_out() {
    let c = cert("deny dn : (forall x:N,P[x]).", "antitheorem t : (forall y:N,P[y]).", "refutation", "dn");
    assert!(term_of(&rewritten(&c)).starts_with(";:'etah1:forall y:N,P y."));
}

#[test]
fn an_annotation_becomes_the_expected_proposition() {
    let c = cert(
        "declare ax : (forall x:N,P[x]).",
        "theorem t : (forall y:N,P[y]).",
        "proof",
        ";:k:forall x:N,P x.<ax:forall x:N,P x:k>",
    );
    assert!(term_of(&rewritten(&c)).starts_with(";:k:forall y:N,P y.<"));
}

#[test]
fn nested_quantifiers_are_printed_one_per_name() {
    let c = cert(
        "declare R : N->N->bool.\ndeclare ax : (forall a,x:N,R[a][x]).",
        "theorem t : (forall x,x2:N,R[x][x2]).",
        "proof",
        "\\x:N.;:k:forall x2:N,R x x2.<ax:forall a,x:N,R a x:x*k>",
    );
    let out = rewritten(&c);
    assert!(out.contains("declare ax : (forall a:N,forall x:N,R[a][x])."), "{out}");
}

#[test]
fn below_a_conjunction_the_difference_is_not_spelled_out() {
    let c = cert("declare ax : (Q/\\forall x:N,P[x]).", "theorem t : (Q/\\forall y:N,P[y]).", "proof", "ax");
    assert_eq!(fellowship_certificate(&c, Origin::Caller).unwrap_err(), UNEXPANDABLE);
}

#[test]
fn a_leaf_that_differs_otherwise_is_left_for_fellowship() {
    // only a wrong kernel accepts this; the certificate keeps the leaf, so Fellowship refuses
    let c = cert("declare ax : (Q).\ndeclare B : bool.", "theorem t : (B).", "proof", "ax");
    let out = fellowship_certificate(&c, Origin::Caller);
    // the right kernel refuses the rewritten term too: an internal error, never a silent pass
    assert!(out.is_err_and(|e| e.contains("refused")));
}

#[test]
fn every_reviewers_and_corpus_certificate_keeps_its_verdict() {
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let (mut written, mut unexpandable, mut unreadable) = (0, 0, 0);
    for folder in ["tests/adversarial/terms", "corpus/certs"] {
        for entry in std::fs::read_dir(root.join(folder)).unwrap() {
            let path = entry.unwrap().path();
            if path.extension().is_none_or(|e| e != "cert") {
                continue;
            }
            let text = std::fs::read_to_string(&path).unwrap();
            // outside the fragment, or a recorded divergence whose kernel verdict is another
            // field (term-verdict): the audit's certificates have neither
            if text.lines().any(|l| l.starts_with("fragment ") || l.starts_with("term-verdict ")) {
                continue;
            }
            // the kernel's verdict: the reviewers' certificates are read as the caller's terms;
            // a corpus certificate holds Fellowship's term and its verdict, kept where the kernel
            // agrees with it
            let input = if text.contains("\nterm-origin fellowship") {
                if check_certificate(&text, Origin::Fellowship).is_err() {
                    continue;
                }
                text.clone()
            } else {
                let Ok((verdict, sites)) = check_direct(&text) else { continue };
                text.lines()
                    .filter(|l| !l.starts_with("verdict ") && !l.starts_with("site "))
                    .map(|l| format!("{l}\n"))
                    .chain(std::iter::once(format!("verdict {verdict}\n")))
                    .chain(sites.iter().map(|s| format!("site {s}\n")))
                    .collect()
            };
            let verdict = input.lines().find_map(|l| l.strip_prefix("verdict ")).unwrap().to_owned();
            let sites = input.lines().filter(|l| l.starts_with("site ")).count();
            match fellowship_certificate(&input, Origin::Caller) {
                Ok(out) if out.contains("\nterm-origin fellowship") => {
                    // a refused Fellowship term, reprinted only: the kernel still agrees with it
                    check_certificate(&out, Origin::Fellowship).unwrap();
                    assert!(!merged(&out), "{}", path.display());
                    written += 1;
                }
                Ok(out) => {
                    let (again, again_sites) = check_direct(&out).unwrap();
                    // the verdict's kind and code; a corpus certificate says `accepted` for strict too
                    let kind = |v: &str| v.split(" at ").next().unwrap().trim_end_matches(" strict").to_owned();
                    let (again, verdict) = (kind(&again), kind(&verdict));
                    assert_eq!(again, verdict, "{}\n{out}", path.display());
                    if again.starts_with("accepted") {
                        assert_eq!(again_sites.len(), sites, "{}", path.display());
                    }
                    assert!(!merged(&out), "{}", path.display());
                    written += 1;
                }
                Err(e) if e == UNEXPANDABLE => unexpandable += 1,
                Err(e) if e.contains("internal") => panic!("{}: {e}", path.display()),
                // an environment refused by decision (D-05, D-06, D-08, D-20): the audit replays
                // the original
                Err(_) => unreadable += 1,
            }
        }
    }
    println!("{written} written, {unexpandable} not spelled out, {unreadable} environments refused");
    assert!(written > 600 && unreadable < 40, "{written} written, {unexpandable} not spelled out, {unreadable} refused");
}
