//! M2: the reader's own tests (print-then-parse identity, Fellowship's
//! printing, substitution, sort errors).  The differential tests against
//! the wrapper and Fellowship are kernel/tools/parse_diff.py and
//! kernel/tools/m2_checks.py.
#![allow(clippy::unwrap_used, clippy::expect_used, clippy::panic, clippy::indexing_slicing)]

use aida_elab::messages::wording;
use aida_elab::{parse_command, parse_foterm, parse_proof_term, parse_prop, print, Arg, Commands, Mode};
use aida_kernel::{inst, subst, Env, Store};

fn reprint_prop(text: &str) -> String {
    let mut st = Store::new();
    let p = parse_prop(&mut st, text, Mode::Printed).unwrap();
    print::prop(&st, p).unwrap()
}

#[test]
fn propositions_print_as_fellowship_prints_them() {
    for (input, printed) in [
        ("forall x:N,P x->Q (f x)", "forall x:N,P x->Q (f x)"),
        ("A -> B -> C", "A->B->C"),
        ("(A->B)->C", "(A->B)->C"),
        ("A-B-C", "A-B-C"),
        ("A-(B-C)", "A-(B-C)"),
        ("(A/\\B)/\\C", "A/\\B/\\C"),
        ("A/\\(B/\\C)", "A/\\(B/\\C)"),
        ("A\\/B/\\C", "A\\/B/\\C"),
        ("(A\\/B)/\\C", "(A\\/B)/\\C"),
        ("~~A", "~~A"),
        ("~(A/\\B)", "~(A/\\B)"),
        ("~forall x:N,P x", "~(forall x:N,P x)"),
        ("A->forall x:N,P x", "A->(forall x:N,P x)"),
        ("(forall x:N,P x)->A", "(forall x:N,P x)->A"),
        // D-02 (plan item 37): one quantifier per name, consecutive ones of one kind and sort
        // printed as one; nested quantifiers over different sorts stay nested
        ("forall x:N,forall y:N,R x y", "forall x,y:N,R x y"),
        ("forall x:N,forall y:M,R x y", "forall x:N,forall y:M,R x y"),
        ("forall x:N,exists y:N,R x y", "forall x:N,exists y:N,R x y"),
        ("exists x,y:N->N,R (x c) y", "exists x,y:N->N,R (x c) y"),
        ("P (f (g x))", "P (f (g x))"),
        ("P [f x] y", "P (f x) y"),
        ("-A", "true-A"),
        ("A-(B->C)", "A-B->C"),
        ("A-B->C", "A-B->C"),
        ("(A-B)->C", "(A-B)->C"),
        ("∀x:N,¬P x ∧ ⊤ ⇒ ⊥", "forall x:N,~P x/\\true->false"),
        ("forall x:(N->N)->N,P x", "forall x:(N->N)->N,P x"),
    ] {
        assert_eq!(reprint_prop(input), printed, "{input}");
        assert_eq!(reprint_prop(printed), printed, "{printed}");
    }
    // `-` is the loosest connective: A-B->C is A-(B->C)
    let mut st = Store::new();
    let a = parse_prop(&mut st, "A-B->C", Mode::Printed).unwrap();
    let b = parse_prop(&mut st, "A-(B->C)", Mode::Printed).unwrap();
    assert_eq!(a, b);
}

#[test]
fn the_command_language_reads_brackets_and_reserves_its_words() {
    let mut st = Store::new();
    let p = parse_prop(&mut st, "forall x:N, P[f[x]] -> ~Q[x]", Mode::Command);
    assert!(p.is_err(), "f[x] is not a term of the command language");
    let p = parse_prop(&mut st, "forall x:N, P[f x] -> ~Q[x]", Mode::Command).unwrap();
    assert_eq!(print::prop(&st, p).unwrap(), "forall x:N,P (f x)->~Q x");
    assert!(parse_prop(&mut st, "P x", Mode::Command).is_err());
    assert!(parse_prop(&mut st, "-A", Mode::Command).is_err());
    assert!(parse_prop(&mut st, "elim -> A", Mode::Command).is_err());
    let c = parse_command(&mut st, "theorem t : [?b:N, ?c] (P[?b] -> Q[?c]).").unwrap();
    assert_eq!(c.verb, "theorem");
    assert!(matches!(c.args.as_slice(), [Arg::LabeledRefProp(_, refs, _)] if refs.len() == 2));
    let c = parse_command(&mut st, "declare f, g : N -> [N -> N]. (* a comment *)").unwrap();
    assert!(matches!(c.args.as_slice(), [Arg::LabeledSort(names, _)] if names.len() == 2));
    assert!(parse_command(&mut st, "by default.").is_ok());
    assert!(parse_command(&mut st, "elim; axiom.").is_err(), "tacticals are not ported (D-10)");
    assert!(parse_command(&mut st, "cut (A) h.").is_ok());
    assert!(parse_command(&mut st, "elim [f c].").is_ok());
}

#[test]
fn proof_terms_print_back_in_both_syntaxes() {
    let mut st = Store::new();
    for (input, fellowship, kernel) in [
        (";:thesis:A->A.<\\x:A.x||thesis>", ";:thesis:A->A.<\\x:A.x||thesis>", ";:thesis:A->A.<\\x:A.x::thesis>"),
        (";:'thesis:A.<thesis||1?>", ";:'thesis:A.<thesis||1?>", ";:'thesis:A.<thesis::1?>"),
        (";:k:B.<?1.1:A:1.1.2?>", ";:k:B.<?1.1||1.1.2?>", ";:k:B.<?1.1:A:1.1.2?>"),
        (";:k:B.<\\x:N.(e*?1)||_F_>", ";:k:B.<\\x:N.(e*?1)||_F_>", ";:k:B.<\\x:N.(e*?1)::_F_>"),
        (";:k:B.<(c,!2)||(x:N).(f x*a)>", ";:k:B.<(c,!2)||(x:N).f x*a>", ";:k:B.<(c,!2)::(x:N).f x*a>"),
        (";:k:B.<(t*e)*?1||\\y:A.(u*2!)>", ";:k:B.<(t*e)*?1||\\y:A.(u*2!)>", ";:k:B.<(t*e)*?1::\\y:A.(u*2!)>"),
        (";:k:B.<_T_||?r*e>", ";:k:B.<_T_||?r*e>", ";:k:B.<_T_::?r*e>"),
        ("μk:B.<λx:A.x||k>", ";:k:B.<\\x:A.x||k>", ";:k:B.<\\x:A.x::k>"),
    ] {
        let pt = parse_proof_term(&mut st, input, None).unwrap();
        assert_eq!(print::proof_term(&st, &pt, Commands::Fellowship).unwrap(), fellowship, "{input}");
        let k = print::proof_term(&st, &pt, Commands::Kernel).unwrap();
        assert_eq!(k, kernel, "{input}");
        let again = parse_proof_term(&mut st, &k, None).unwrap();
        assert_eq!(again, pt, "{k}");
    }
}

fn subst_text(p: &str, n: &str, u: &str) -> Result<String, String> {
    let mut st = Store::new();
    let p = parse_prop(&mut st, p, Mode::Printed).unwrap();
    let n = st.name(n).unwrap();
    let u = parse_foterm(&mut st, u, Mode::Printed).unwrap();
    match subst(&mut st, p, n, u) {
        Ok(r) => Ok(print::prop(&st, r).unwrap()),
        Err(e) => Err(wording(&st, &e).unwrap()),
    }
}

#[test]
fn substitution_is_fellowships() {
    assert_eq!(subst_text("P x->Q x", "x", "f c").unwrap(), "P (f c)->Q (f c)");
    // stops where the name is bound, or not free
    assert_eq!(subst_text("forall x:N,P x", "x", "c").unwrap(), "forall x:N,P x");
    assert_eq!(subst_text("forall y:N,P y", "x", "c").unwrap(), "forall y:N,P y");
    // renames a binder that would capture: y -> y2 (fresh_variant)
    assert_eq!(subst_text("forall y:N,R x y", "x", "y").unwrap(), "forall y2:N,R y y2");
    assert_eq!(subst_text("forall y:N,R x y y2", "x", "y").unwrap(), "forall y3:N,R y y3 y2");
    assert_eq!(subst_text("forall y,z:N,R x y z", "x", "g y z").unwrap(), "forall y2,z2:N,R (g y z) y2 z2");
    // a propositional symbol of that name: Fellowship's assertion (D-07)
    assert!(subst_text("x->P x", "x", "c").is_err());
}

#[test]
fn the_instance_of_a_quantifier_follows_amendment_7() {
    let mut st = Store::new();
    let p = parse_prop(&mut st, "forall x,y:N,R x y", Mode::Printed).unwrap();
    let c = parse_foterm(&mut st, "y", Mode::Printed).unwrap();
    let r = inst(&mut st, p, c).unwrap().unwrap();
    assert_eq!(print::prop(&st, r).unwrap(), "forall y2:N,R y y2");
    let q = parse_prop(&mut st, "exists x:N,P x", Mode::Printed).unwrap();
    let r = inst(&mut st, q, c).unwrap().unwrap();
    assert_eq!(print::prop(&st, r).unwrap(), "P y");
    let a = parse_prop(&mut st, "A->B", Mode::Printed).unwrap();
    assert_eq!(inst(&mut st, a, c).unwrap(), None);
}

fn run_script(lines: &[&str]) -> Vec<String> {
    let mut st = Store::new();
    let mut env = Env::new();
    let mut out = Vec::new();
    for line in lines {
        let cmd = parse_command(&mut st, line).unwrap();
        let r = match (cmd.verb.as_str(), cmd.args.as_slice()) {
            ("declare", [Arg::LabeledSort(names, s)]) => env.declare_sorts(&mut st, names, *s),
            ("declare", [Arg::LabeledProp(names, p)]) => env.declare_axiom(&mut st, names[0], *p),
            ("theorem", [Arg::LabeledProp(_, p)]) => aida_elab::referents::referent_env(&mut st, *p, None, &env.sign)
                .and_then(|refs| env.check_statement(&mut st, *p, &refs)),
            ("theorem", [Arg::LabeledRefProp(_, given, p)]) => {
                aida_elab::referents::referent_env(&mut st, *p, Some(given), &env.sign)
                    .and_then(|refs| env.check_statement(&mut st, *p, &refs))
            }
            _ => panic!("{line}"),
        };
        out.push(match r {
            Ok(()) => "OK".to_owned(),
            Err(e) => wording(&st, &e).unwrap(),
        });
    }
    out
}

#[test]
fn sort_errors_are_fellowships() {
    let r = run_script(&[
        "declare N : type.",
        "declare P : N -> bool.",
        "declare f : N -> N.",
        "declare c : N.",
        "declare A : bool.",
        "declare g : X -> Y.",
        "declare N : type.",
        "declare h : A.",
        "theorem t1 : (P[c] -> Q[c]).",
        "theorem t2 : (P[f]).",
        "theorem t3 : (P[c c]).",
        "theorem t4 : (A[c]).",
        "theorem t5 : (P).",
        "theorem t6 : (forall x:N, P[x] -> A).",
        "theorem t7 : (P[?b]).",
        "theorem t8 : (P[f ?b] -> A).",
        "theorem t9 : (P[?b ?c]).",
        "theorem t10 : [?b:A] (P[?b]).",
        "theorem t11 : [?b] (P[?c]).",
    ]);
    assert_eq!(
        r,
        [
            "OK",
            "OK",
            "OK",
            "OK",
            "OK",
            "Symbol Y undefined",
            "A symbol named N is already defined. Be more imaginative !",
            "A is a proposition, not a sort.",
            "Symbol Q undefined",
            "Predicate P of type N->bool cannot be applied to f of type N->N.",
            "Term c of type N is not a function, it cannot be applied.",
            "Proposition A of type bool is not a predicate, it cannot be applied.",
            "Proposition P of type N->bool is not a boolean.",
            "OK",
            "OK",
            "OK",
            "The sort of the referent ?b cannot be inferred: give it, as in [?b:SORT].",
            "The referent ?b is used with the sort A and with the sort N.",
            "The referent ?c is missing from the theorem's referent environment.",
        ]
    );
}

#[test]
fn a_co_abstraction_ending_in_a_destructor_is_read_as_printed() {
    // SPEC C.3, C.4: Fellowship prints both trees as the same shape
    let mut st = Store::new();
    for (text, reading) in [
        // the longest body that leaves a proof on the right
        (";:k:A.<\\y:P.(x:N).a*b*t||a>", "(sonc (colam y (sym P) (destruct x (ssym N) (cons (di a) (id b)))) (di t))"),
        // 2? is no proof: the body is 2? alone
        (";:k:A.<\\y:P.(x:N).2?*t||a>", "(sonc (colam y (sym P) (destruct x (ssym N) (laog 2))) (di t))"),
        // Fellowship parenthesises (b*c)*t, not a*(b*c): the reading printed as the text
        (
            ";:k:A.<\\y:P.(x:N).a*(b*c)*t||a>",
            "(sonc (colam y (sym P) (destruct x (ssym N) (id a))) (sonc (cons (di b) (id c)) (di t)))",
        ),
        (
            ";:k:A.<\\y:P.(x:N).a*(b*c)*t:A:a>",
            "(sonc (colam y (sym P) (destruct x (ssym N) (id a))) (sonc (cons (di b) (id c)) (di t)))",
        ),
        // nested destructors
        (
            ";:k:A.<\\y:P.(x:N).(z:N).a*t||a>",
            "(sonc (colam y (sym P) (destruct x (ssym N) (destruct z (ssym N) (id a)))) (di t))",
        ),
    ] {
        let pt = parse_proof_term(&mut st, text, None).unwrap();
        let dumped = aida_elab::dump::proof_term(&st, &pt).unwrap();
        assert!(dumped.contains(reading), "{text}\n  {dumped}");
    }
    let pt = parse_proof_term(&mut st, ";:k:A.<\\y:P.(x:N).a*b*t||a>", None).unwrap();
    let k = print::proof_term(&st, &pt, Commands::Kernel).unwrap();
    assert_eq!(k, ";:k:A.<(\\y:P.(x:N).a*b)*t::a>");
    assert_eq!(parse_proof_term(&mut st, &k, None).unwrap(), pt);
}

#[test]
fn an_ill_sorted_head_is_parenthesised() {
    // found by cargo fuzz: printed bare, (forall x:N,R x) x reads back as forall x:N,R x x
    for text in ["(forall x:N,R x) x", "(~P) x", "(A->B) x y"] {
        assert_eq!(reprint_prop(text), text);
    }
}

#[test]
fn the_command_language_printer_reads_back_in_the_command_language() {
    let mut st = Store::new();
    for text in [
        "forall x:N,P x->Q (f x)",
        "R x (g (f c))",
        "forall f:[N->N]->N,exists y:N,~(P y-A)",
        "(forall x:N,R x) x",
        "A-B->C",
    ] {
        let p = parse_prop(&mut st, text, Mode::Printed).unwrap();
        let command = print::prop_command(&st, p).unwrap();
        assert_eq!(parse_prop(&mut st, &command, Mode::Command).unwrap(), p, "{command}");
    }
    let p = parse_prop(&mut st, "forall x:(N->N)->N,P (x c)", Mode::Printed).unwrap();
    assert_eq!(print::prop_command(&st, p).unwrap(), "forall x:[N->N]->N,P[x c]");
}
