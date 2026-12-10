//! Direct trusted-kernel checks (bypassing elaboration, which also rejects wrong constructors).
use aida_elab::{parse_foterm, parse_prop, Mode};
use aida_kernel::{alpha_eq, check_statement, inst, term_subst, Body, Cmd, Ctx, Env, Error, Logic, Sort, Store, Term};

#[test]
fn alpha_equivalence_respects_levels_free_names_and_each_constructor() -> Result<(), String> {
    let a = "forall x,y:N,exists z:N,(P (f x) y z -> ~A) - (true -> false)";
    let renamed = "forall a,b:N,exists c:N,(P (f a) b c -> ~A) - (true -> false)";
    let mut store = Store::new();
    let mut check = |p: &str, q: &str, expected: bool| -> Result<(), String> {
        let p = parse_prop(&mut store, p, Mode::Printed).map_err(|e| format!("{e:?}"))?;
        let q = parse_prop(&mut store, q, Mode::Printed).map_err(|e| format!("{e:?}"))?;
        assert_eq!(alpha_eq(&store, p, q).map_err(|e| format!("{e:?}"))?, expected);
        Ok(())
    };
    check(a, renamed, true)?;
    for wrong in [
        renamed.replace("a,b", "b,a"),
        renamed.replace("exists c", "forall c"),
        renamed.replace("c:N", "c:M"),
        renamed.replace("a,b:N", "a,b,d:N"),
        renamed.replace("f a", "g a"),
        renamed.replace("f a", "f b"),
        renamed.replace("f a", "h"),
        renamed.replace("f a", "f x"),
        renamed.replace(") b c", ") b q"),
        renamed.replace(") b c", ") c b"),
        renamed.replace("P (f", "Q (f"),
        renamed.replace("~A", "~B"),
        renamed.replace("true -> false", "true - false"),
        renamed.replace("true -> false", "false -> false"),
        renamed.replace("true -> false", "true -> true"),
    ] {
        check(a, &wrong, false)?;
    }
    check("forall x:N,exists y:N,P x", "forall a:N,exists b:N,P b", false)?;
    check("forall x:N,P x", "forall y:N,P x", false)?;
    // G2 review, condition 4: bound propositional symbols and heads by their binding
    check("forall p:bool,p", "forall q:bool,p", false)?;
    check("forall p:bool,p", "forall q:bool,q", true)?;
    check("forall p:bool,q", "forall q:bool,q", false)?;
    check("forall P:N->bool,forall y:N,P y", "forall Q:N->bool,forall y:N,Q y", true)?;
    check("forall P:N->bool,forall y:N,P y", "forall Q:N->bool,forall y:N,P y", false)?;
    check("forall p,q:bool,p->q", "forall q,p:bool,q->p", true)?;
    check("forall p,q:bool,p->q", "forall q,p:bool,p->q", false)?;
    Ok(())
}

#[test]
fn store_lookups_free_names_and_substitution_in_either_operand() -> Result<(), String> {
    let mut st = Store::new();
    let x = st.name("x").map_err(|e| format!("{e:?}"))?;
    let y = st.name("y").map_err(|e| format!("{e:?}"))?;
    assert_eq!(st.find_name("x"), Some(x));
    assert_eq!(st.find_name("absent"), None);
    let p = parse_prop(&mut st, "forall x:N,R x y", Mode::Printed).map_err(|e| format!("{e:?}"))?;
    assert_eq!(st.free_names(p).map_err(|e| format!("{e:?}"))?, &[y]);
    let u = st.sym_term("c").map_err(|e| format!("{e:?}"))?;
    for (before, after) in [("x y", "c y"), ("y x", "y c"), ("x x", "c c"), ("y y", "y y")] {
        let t = parse_foterm(&mut st, before, Mode::Printed).map_err(|e| format!("{e:?}"))?;
        let q = parse_foterm(&mut st, after, Mode::Printed).map_err(|e| format!("{e:?}"))?;
        assert_eq!(term_subst(&mut st, t, x, u).map_err(|e| format!("{e:?}"))?, q);
    }
    Ok(())
}

#[test]
fn explicit_rules_check_the_constructor_before_its_children() -> Result<(), String> {
    let mut st = Store::new();
    let mut env = Env::new();
    let f = |e: Error| format!("{e:?}");
    let boolean = st.sort(Sort::Prop).map_err(f)?;
    let set = st.sort(Sort::Set).map_err(f)?;
    let n = st.name("N").map_err(f)?;
    env.declare_sorts(&mut st, &[n], set).map_err(f)?;
    let s = st.sort(Sort::Sym(n)).map_err(f)?;
    let affine = st.name("_").map_err(f)?;
    let u = st.name("u").map_err(f)?;
    let bot = st.falsity().map_err(f)?;
    let top = st.truth().map_err(f)?;
    let p = parse_prop(&mut st, "true - true", Mode::Printed).map_err(|e| format!("{e:?}"))?;
    let forall = parse_prop(&mut st, "forall z:N,true", Mode::Printed).map_err(|e| format!("{e:?}"))?;
    let exists = parse_prop(&mut st, "exists z:N,true", Mode::Printed).map_err(|e| format!("{e:?}"))?;
    let logic = Logic { classical: true, minimal: false };
    let hyp = Term::Var(affine);
    let site = Ctx::Site(aida_kernel::SiteKind::Obligation, "1".into());
    let lam = Term::Lam(affine, top, Box::new(Term::TrueIntro));
    let lamfo = Term::LamFo(u, s, Box::new(Term::TrueIntro));
    let destruct = Ctx::Destruct(u, s, Box::new(site.clone()));
    let bad_sort = Ctx::Destruct(u, boolean, Box::new(site.clone()));
    for (body, goal, error) in [
        (Body::Proof(&lam), p, Error::ConstructorMismatch),
        (Body::Proof(&lamfo), exists, Error::ConstructorMismatch),
        (Body::Refutation(&destruct), forall, Error::ConstructorMismatch),
        (Body::Refutation(&bad_sort), exists, Error::AnnotationMismatch),
        (Body::Proof(&hyp), top, Error::HypCclMatch(affine)),
        (Body::Proof(&Term::TrueIntro), bot, Error::ConstructorMismatch),
    ] {
        assert_eq!(check_statement(&mut st, &env, logic, goal, &[], body, vec![]).err().map(|r| r.error), Some(error));
    }
    assert!(check_statement(&mut st, &env, logic, top, &[], Body::Proof(&Term::TrueIntro), vec![]).is_ok());
    assert!(check_statement(&mut st, &env, logic, exists, &[], Body::Refutation(&destruct), vec![]).is_ok());
    // `_` cannot be declared (D-06, plan item 37); the checker's own test for a `_` in Σ
    // stays as a defence, reached here by entering it into Σ directly
    assert_eq!(env.declare_sorts(&mut st, &[affine], boolean), Err(Error::AffineDeclared));
    env.sign.push(affine, boolean);
    let ax = st.name("a").map_err(f)?;
    env.declare_axiom(&mut st, ax, top).map_err(f)?;
    let cut = Term::Mu(affine, top, Box::new(Cmd { term: Term::Var(ax), formula: top, ctx: site }));
    for body in [&hyp, &cut] {
        assert_eq!(
            check_statement(&mut st, &env, logic, top, &[], Body::Proof(body), vec![]).err().map(|r| r.error),
            Some(Error::AffineInContextBug)
        );
    }
    assert!(check_statement(&mut st, &env, logic, top, &[], Body::Proof(&Term::Var(ax)), vec![]).is_ok());
    Ok(())
}

/// Any error as text (kernel errors and parse errors alike).
fn d<E: std::fmt::Debug>(e: E) -> String {
    format!("{e:?}")
}

/// Plan item 32 (a), DIVERGENCES D-20: none of the four quantifier rules applies to a quantifier
/// whose sort's result is `bool` or that is `type`; the refusal names its first name and comes
/// before the other tests of the rule.
#[test]
fn no_quantifier_rule_for_propositions_predicates_or_sorts() -> Result<(), String> {
    let mut st = Store::new();
    let mut env = Env::new();
    let boolean = st.sort(Sort::Prop).map_err(d)?;
    let set = st.sort(Sort::Set).map_err(d)?;
    let n = st.name("N").map_err(d)?;
    env.declare_sorts(&mut st, &[n], set).map_err(d)?;
    let s = st.sort(Sort::Sym(n)).map_err(d)?;
    let predicate = st.sort(Sort::Arr(s, boolean)).map_err(d)?;
    let c = st.name("c").map_err(d)?;
    env.declare_sorts(&mut st, &[c], s).map_err(d)?;
    let witness = st.sym_term("c").map_err(d)?;
    let u = st.name("u").map_err(d)?;
    let logic = Logic { classical: true, minimal: false };
    let site = Ctx::Site(aida_kernel::SiteKind::Obligation, "1".into());
    for (spelling, sort) in [("bool", boolean), ("N->bool", predicate), ("type", set)] {
        let forall = parse_prop(&mut st, &format!("forall p,q:{spelling},true"), Mode::Printed).map_err(d)?;
        let exists = parse_prop(&mut st, &format!("exists p,q:{spelling},true"), Mode::Printed).map_err(d)?;
        let first = st.find_name("p").ok_or("no name p")?;
        let lamfo = Term::LamFo(u, sort, Box::new(Term::TrueIntro));
        let pair = Term::Pair(witness, Box::new(Term::TrueIntro));
        let consfo = Ctx::ConsFo(witness, Box::new(site.clone()));
        let destruct = Ctx::Destruct(u, sort, Box::new(site.clone()));
        for (body, goal) in [
            (Body::Proof(&lamfo), forall),
            (Body::Proof(&pair), exists),
            (Body::Refutation(&consfo), forall),
            (Body::Refutation(&destruct), exists),
        ] {
            let got = check_statement(&mut st, &env, logic, goal, &[], body, vec![]).err().map(|r| r.error);
            assert_eq!(got, Some(Error::PredicateVariable(first)), "{spelling}");
        }
    }
    // a quantifier over individuals still takes the rules
    let forall = parse_prop(&mut st, "forall p:N,true", Mode::Printed).map_err(d)?;
    let lamfo = Term::LamFo(u, s, Box::new(Term::TrueIntro));
    assert!(check_statement(&mut st, &env, logic, forall, &[], Body::Proof(&lamfo), vec![]).is_ok());
    Ok(())
}

/// Plan item 32 (c), DIVERGENCES D-21: a renamed binder's new name avoids the quantifier's own
/// names, used in the body or not (G3 review 2.2: Fellowship gives `forall a2,a2:N, R a2 a`).
#[test]
fn a_renamed_binder_avoids_the_names_of_its_quantifier() -> Result<(), String> {
    let mut st = Store::new();
    let ax = parse_prop(&mut st, "forall e:N, forall a,a2:N, R a e", Mode::Printed).map_err(d)?;
    let a = st.sym_term("a").map_err(d)?;
    // since D-02 the nodes bind one name each, so the renamed binder is chosen against the
    // inner quantifier's name; the instance is the intended one up to bound names (D-01)
    let got = inst(&mut st, ax, a).map_err(d)?.ok_or("not a quantifier")?;
    let want = parse_prop(&mut st, "forall a3,a2:N, R a3 a", Mode::Printed).map_err(d)?;
    assert!(alpha_eq(&st, got, want).map_err(d)?);
    // and not Fellowship's, whose renamed binder took the quantifier's other name
    let fellowship = parse_prop(&mut st, "forall a2,a2:N, R a2 a", Mode::Printed).map_err(d)?;
    assert!(!alpha_eq(&st, got, fellowship).map_err(d)?);
    // a name of the quantifier that the body uses was avoided before, as Fellowship does
    let bx = parse_prop(&mut st, "forall e:N, forall a,a2:N, R a a2 e", Mode::Printed).map_err(d)?;
    let got = inst(&mut st, bx, a).map_err(d)?.ok_or("not a quantifier")?;
    let want = parse_prop(&mut st, "forall a3,a2:N, R a3 a2 a", Mode::Printed).map_err(d)?;
    assert!(alpha_eq(&st, got, want).map_err(d)?);
    Ok(())
}
