//! The wrapper's grammar read by the kernel (wrapper.rs; the parser switch of PLAN M5): the
//! trees of `core/ac/syntax.py` for the texts it reads, a refusal for the texts it refuses.
//! The whole suite under `ACDC_PARSER=shadow` compares the two on every text it parses.
#![allow(clippy::unwrap_used, clippy::expect_used, clippy::panic, clippy::indexing_slicing)]

use aida_elab::wrapper::{parse_wrapper, WOp, WProof, WProp, WSort, WTerm, Wrapper};

fn sym(n: &str) -> WProp {
    WProp::Sym(n.into())
}

fn prop(text: &str) -> WProp {
    match parse_wrapper(text, "prop").unwrap() {
        Wrapper::Prop(p) => p,
        other => panic!("{other:?}"),
    }
}

fn proof(text: &str, start: &str) -> WProof {
    match parse_wrapper(text, start).unwrap_or_else(|e| panic!("{text}: {e}")) {
        Wrapper::Proof(p) => p,
        other => panic!("{other:?}"),
    }
}

#[test]
fn co_negation_is_not_a_subtraction_from_true() {
    assert_eq!(
        prop("-A -> true-A"),
        WProp::Bin(
            WOp::Minus,
            Box::new(WProp::Bin(WOp::Imp, Box::new(WProp::CoNeg(Box::new(sym("A")))), Box::new(WProp::True))),
            Box::new(sym("A"))
        )
    );
    assert_eq!(prop("~-A"), WProp::Neg(Box::new(WProp::CoNeg(Box::new(sym("A"))))));
    assert_eq!(prop("¬⊤"), WProp::Neg(Box::new(WProp::True)));
}

#[test]
fn quantifiers_only_outermost_or_in_parentheses() {
    let q = prop("forall x,y:N, P x [f y]");
    assert!(matches!(&q, WProp::Quant(true, names, WSort::Sym(n), _) if names == &["x", "y"] && n == "N"));
    assert!(parse_wrapper("A -> forall x:N, P x", "prop").is_err());
    assert!(parse_wrapper("A -> (∀x:N, P x)", "prop").is_ok());
    assert!(parse_wrapper("A /\\ B", "prop").is_err());
}

#[test]
fn keywords_need_a_boundary() {
    assert_eq!(prop("truef"), sym("truef"));
    assert_eq!(prop("type_x"), sym("type_x"));
    assert!(parse_wrapper("type", "prop").is_err());
    assert_eq!(
        parse_wrapper("type -> [bool]", "sort").unwrap(),
        Wrapper::Sort(WSort::Arr(Box::new(WSort::Set), Box::new(WSort::Prop)))
    );
}

#[test]
fn leaves_and_sites_may_carry_an_annotation() {
    assert_eq!(
        proof("μk:A.<x:A||k>", "term"),
        WProof::Mu(
            "k".into(),
            sym("A"),
            Box::new(WProof::Di("x".into(), Some(sym("A")))),
            Box::new(WProof::Id("k".into(), None))
        )
    );
    assert_eq!(proof("?1.2:A", "term"), WProof::Goal("1.2".into(), Some(sym("A"))));
    assert_eq!(proof("1:A?", "context"), WProof::Laog("1".into(), Some(sym("A"))));
    assert_eq!(proof("IN?", "context"), WProof::Laog("IN".into(), None));
    assert_eq!(proof("?OUT", "term"), WProof::Goal("OUT".into(), None));
    assert!(parse_wrapper("foo?", "context").is_err());
    assert_eq!(proof("_T_", "term"), WProof::Di("_T_".into(), None));
}

#[test]
fn commands_are_written_with_two_bars() {
    assert!(parse_wrapper(";:k:A.<x:A:k>", "term").is_err());
    assert!(parse_wrapper(";:k:A.<x||k>", "term").is_ok());
    assert!(parse_wrapper(";:'k:A.<x||k>", "context").is_ok());
}

#[test]
fn the_slot_decides_the_reading_of_a_star() {
    assert_eq!(
        proof("x*y", "term"),
        WProof::Sonc(Box::new(WProof::Id("x".into(), None)), Box::new(WProof::Di("y".into(), None)))
    );
    assert_eq!(
        proof("x*y", "context"),
        WProof::Cons(Box::new(WProof::Di("x".into(), None)), Box::new(WProof::Id("y".into(), None)))
    );
    let fo = WTerm::App(
        Box::new(WTerm::App(Box::new(WTerm::Sym("f".into())), Box::new(WTerm::Sym("x".into())))),
        Box::new(WTerm::Sym("y".into())),
    );
    assert_eq!(proof("(f x) y*e", "context"), WProof::ConsFo(fo, Box::new(WProof::Id("e".into(), None))));
    assert_eq!(
        proof("?x*e", "context"),
        WProof::ConsFo(WTerm::Sym("?x".into()), Box::new(WProof::Id("e".into(), None)))
    );
    assert!(parse_wrapper("(f x)*e", "context").is_err());
}

#[test]
fn a_destructor_after_a_co_abstraction_gives_back_the_proof_on_the_right() {
    let t = proof("\\y:A.(x:N).e*t", "term");
    assert_eq!(
        t,
        WProof::Sonc(
            Box::new(WProof::Admal(
                "y".into(),
                sym("A"),
                Box::new(WProof::Destruct("x".into(), WSort::Sym("N".into()), Box::new(WProof::Id("e".into(), None))))
            )),
            Box::new(WProof::Di("t".into(), None))
        )
    );
}

#[test]
fn deep_text_is_refused_not_a_crash() {
    // read on a thread with a deep stack, as the binding does
    let text = format!("{}A{}", "(".repeat(200_000), ")".repeat(200_000));
    let r = std::thread::Builder::new().stack_size(1 << 30).spawn(move || parse_wrapper(&text, "prop").is_err());
    assert!(r.unwrap().join().unwrap());
}
