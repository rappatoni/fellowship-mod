//! Version 1 text certificates (SPEC E.1). Structural or parse errors are
//! distinct from the calculus refusing a well-formed term.
use std::collections::{BTreeMap, BTreeSet};

use aida_kernel::{Env, Error, Logic, Name, PropId, Refusal, Side, Site, SiteKind, SortId, Store};

use crate::derived::eliminate_negation;
use crate::elaborate::{check, Statement};
use crate::referents::referent_env;
use crate::root::Origin;
use crate::{parse_command, parse_proof_term, print, Arg};

type R<T> = Result<T, String>;

/// The code of SPEC Part D a refusal is reported with.
pub fn code(error: &Error) -> &'static str {
    match error {
        Error::Corrupt(_) => "Internal_error",
        Error::Undefined(_) => "Undefined",
        Error::NotAFun(..) => "Not_a_fun",
        Error::FunApplyErr(..) => "Fun_apply_err",
        Error::NotAPred(..) => "Not_a_pred",
        Error::PredApplyErr(..) => "Pred_apply_err",
        Error::PropKind(..) => "Prop_kind",
        Error::PropNotSort(_) => "Prop_not_sort",
        Error::NotASort(_) => "Not_a_sort",
        Error::PredicateVariable(_) => "Predicate_variable",
        Error::ReferentSort(_) => "Referent_sort",
        Error::ReferentConflict(..) => "Referent_conflict",
        Error::ReferentUnlisted(_) => "Referent_unlisted",
        Error::ReferentKind(..) => "Referent_kind",
        Error::NameClash(_) => "Name_clash",
        Error::AffineDeclared => "Affine_declared",
        Error::HypCclMatch(_) => "Hyp_ccl_match",
        Error::NotTrivial => "Not_trivial",
        Error::AffineFirstOrderBinder => "Affine_first_order_binder",
        Error::AffineInContextBug => "Affine_in_context_bug",
        Error::MinimalUndef => "Minimal_undef",
        Error::TypeMismatch(..) => "Type_mismatch",
        Error::ConstructorMismatch => "ConstructorMismatch",
        Error::AnnotationMismatch => "AnnotationMismatch",
        Error::OutsideFragment => "Outside_fragment",
        Error::CutFormulaUnknown => "cut_formula_unknown",
        Error::InvalidStatementWrapper => "Invalid_statement_wrapper",
    }
}

fn describe(e: Error) -> String {
    format!("{} ({e:?})", code(&e))
}

fn declare(st: &mut Store, env: &mut Env, line: &str) -> R<()> {
    let c = parse_command(st, line).map_err(|e| format!("{e:?}"))?;
    match (c.verb.as_str(), c.args.as_slice()) {
        ("declare", [Arg::LabeledSort(ns, s)]) => env.declare_sorts(st, ns, *s),
        (v, [Arg::LabeledProp(ns, p)]) if ns.len() == 1 => {
            let Some(&n) = ns.first() else { return Err("missing declaration name".into()) };
            let p = eliminate_negation(st, *p).map_err(describe)?;
            if v == "declare" {
                env.declare_axiom(st, n, p)
            } else {
                env.deny(st, n, p)
            }
        }
        _ => return Err(format!("invalid environment command {line}")),
    }
    .map_err(describe)
}

pub(crate) struct Header {
    pub(crate) side: Side,
    pub(crate) prop: PropId,
    pub(crate) refs: Vec<(Name, SortId)>,
}

fn header(st: &mut Store, env: &mut Env, line: &str) -> R<Header> {
    let cmd = parse_command(st, line).map_err(|e| format!("statement: {e:?}"))?;
    let side = match cmd.verb.as_str() {
        "theorem" => Side::Right,
        "antitheorem" => Side::Left,
        _ => return Err("expected theorem or antitheorem".into()),
    };
    let (p, given) = match cmd.args.as_slice() {
        [Arg::LabeledProp(ns, p)] if ns.len() == 1 => (*p, None),
        [Arg::LabeledRefProp(ns, refs, p)] if ns.len() == 1 => (*p, Some(refs.as_slice())),
        _ => return Err("expected one named statement".into()),
    };
    let refs = referent_env(st, p, given, &env.sign).map_err(describe)?;
    let prop = eliminate_negation(st, p).map_err(describe)?;
    env.check_statement(st, prop, &refs).map_err(describe)?;
    Ok(Header { side, prop, refs })
}

#[derive(Default)]
pub(crate) struct Certificate<'a> {
    pub(crate) fields: BTreeMap<&'a str, &'a str>,
    pub(crate) declarations: Vec<&'a str>,
    pub(crate) sites: Vec<&'a str>,
}

impl<'a> Certificate<'a> {
    pub(crate) fn parse(text: &'a str) -> R<Self> {
        let mut lines = text.lines().map(str::trim).filter(|s| !s.is_empty() && !s.starts_with('#'));
        if lines.next() != Some("aida-certificate 1") {
            return Err("expected aida-certificate 1".into());
        }
        let mut data = Self::default();
        for line in lines {
            let (field, value) = line.split_once(' ').ok_or_else(|| format!("missing field value: {line}"))?;
            match field {
                "declare" | "deny" => data.declarations.push(line),
                "site" => data.sites.push(value),
                "sent-term" | "refused-step" => {}
                "id" | "logic" | "fragment" | "side" | "statement" | "term" | "term-origin" | "term-verdict"
                | "term-site-prop" | "verdict" | "sent-term-kernel" | "sent-verdict" | "divergence"
                | "environment-divergence" | "sent-divergence" => {
                    if data.fields.insert(field, value).is_some() {
                        return Err(format!("duplicate {field}"));
                    }
                }
                _ => return Err(format!("unknown field {field}")),
            }
        }
        Ok(data)
    }

    pub(crate) fn get(&self, field: &str) -> R<&'a str> {
        self.fields.get(field).copied().ok_or_else(|| format!("missing {field}"))
    }
}

fn outcome(result: &Result<Vec<Site>, Refusal>, refs: &[(Name, SortId)], expected: &str) -> R<String> {
    let words: Vec<_> = expected.split_whitespace().collect();
    let actual = match result {
        Ok(sites) if sites.is_empty() && refs.is_empty() => "accepted strict".to_owned(),
        Ok(_) => "accepted".to_owned(),
        Err(r) => {
            let path = r.path.iter().map(u32::to_string).collect::<Vec<_>>().join(".");
            format!("refused {} at {}", code(&r.error), if path.is_empty() { "root" } else { &path })
        }
    };
    let agrees = match (words.as_slice(), result) {
        (["accepted"], Ok(_)) => true,
        (["accepted", "strict"], _) => actual == "accepted strict",
        (["refused", c, rest @ ..], Err(r)) if *c == "?" || *c == code(&r.error) => match rest {
            [] => true,
            ["at", "step", n] => n.parse::<u32>().is_ok(), // a step number belongs to the reference replay
            ["at", path] => actual.split_whitespace().last() == Some(*path),
            _ => false,
        },
        _ => false,
    };
    if agrees {
        Ok(actual)
    } else {
        Err(format!("expected {expected}, got {actual}"))
    }
}

pub(crate) fn evaluate(st: &mut Store, s: &Statement<'_>, text: &str, origin: Origin) -> R<Result<Vec<Site>, Refusal>> {
    let ast = match parse_proof_term(st, text, Some(s.side == Side::Left)) {
        Ok(ast) => ast,
        Err(crate::ParseError::Store(Error::OutsideFragment)) => {
            return Ok(Err(Refusal { error: Error::OutsideFragment, path: Vec::new() }))
        }
        Err(e) => return Err(format!("proof term: {e:?}")),
    };
    Ok(check(st, s, &ast, origin))
}

/// Compare site numbers, their kinds, sides and visible entries. Order matters for
/// hypotheses and conclusions, while the reference can enumerate variables in another order.
pub(crate) fn site_text(st: &Store, s: &Site) -> R<String> {
    fn entries(st: &Store, v: &[(Name, PropId)]) -> Result<String, Error> {
        v.iter()
            .map(|(n, p)| Ok(format!("{}:{}", st.text(*n)?, print::prop(st, *p)?)))
            .collect::<Result<Vec<_>, Error>>()
            .map(|v| v.join(", "))
    }
    let vars = s
        .vars
        .iter()
        .map(|(n, v)| Ok(format!("{}:{}", st.text(*n)?, print::sort(st, *v)?)))
        .collect::<Result<Vec<_>, Error>>()
        .map_err(describe)?;
    let kind = match s.kind {
        SiteKind::Obligation => "obligation",
        SiteKind::Delegation => "delegation",
    };
    let side = match s.side {
        Side::Right => "right",
        Side::Left => "left",
    };
    Ok(format!(
        "{} {kind} {side} : hyps {} ; ccls {} ; vars {} ; {}",
        s.id,
        entries(st, &s.hyps).map_err(describe)?,
        entries(st, &s.ccls).map_err(describe)?,
        vars.join(", "),
        print::prop(st, s.prop).map_err(describe)?
    ))
}

fn site_parts(line: &str) -> R<(&str, BTreeSet<&str>, &str)> {
    let (scope, last) = line.split_once(" ; vars ").ok_or_else(|| format!("invalid site {line}"))?;
    let (vars, prop) = last.split_once(" ; ").ok_or_else(|| format!("invalid vars in site {line}"))?;
    Ok((scope, vars.split(", ").filter(|s| !s.is_empty()).collect(), prop))
}

/// Two printed propositions are the same up to the names of bound variables (D-01) and the
/// merging of quantifiers in print (D-02): both read into the store and compared with `≡`.
/// Text that does not read is compared as text.
fn same_prop(st: &mut Store, got: &str, expected: &str) -> bool {
    if got == expected {
        return true;
    }
    let (Ok(a), Ok(b)) = (
        crate::parser::parse_prop(st, got, crate::lexer::Mode::Printed),
        crate::parser::parse_prop(st, expected, crate::lexer::Mode::Printed),
    ) else {
        return false;
    };
    aida_kernel::alpha_eq(st, a, b).unwrap_or(false)
}

/// A site's scope `ID KIND SIDE : hyps x:A, y:B ; ccls …`, its entries compared by name and,
/// up to `same_prop`, by proposition (entries are joined by ", ", which no printed
/// proposition contains).
fn same_scope(st: &mut Store, got: &str, expected: &str) -> bool {
    if got == expected {
        return true;
    }
    fn split(scope: &str) -> Option<(&str, &str, &str)> {
        let (head, rest) = scope.split_once(" : hyps ")?;
        let (hyps, ccls) = rest.split_once(" ; ccls ")?;
        Some((head, hyps, ccls))
    }
    let (Some((gh, ghyps, gccls)), Some((eh, ehyps, eccls))) = (split(got), split(expected)) else {
        return false;
    };
    let entries = |list: &str| -> Vec<(String, String)> {
        list.trim()
            .split(", ")
            .filter(|e| !e.is_empty())
            .filter_map(|e| e.split_once(':').map(|(n, p)| (n.to_owned(), p.to_owned())))
            .collect()
    };
    let mut same_list = |g: &str, e: &str| -> bool {
        let (g, e) = (entries(g), entries(e));
        g.len() == e.len() && g.iter().zip(e.iter()).all(|((gn, gp), (en, ep))| gn == en && same_prop(st, gp, ep))
    };
    gh == eh && same_list(ghyps, ehyps) && same_list(gccls, eccls)
}

fn compare_sites(st: &mut Store, actual: &[Site], expected: &[&str], correction: Option<(&str, &str)>) -> R<()> {
    let mut by_id = BTreeMap::new();
    for &line in expected {
        let id = line.split_whitespace().next().ok_or("missing site number")?;
        if by_id.insert(id, line).is_some() {
            return Err(format!("duplicate expected site {id}"));
        }
    }
    for s in actual {
        let exp = by_id.remove(s.id.as_str()).ok_or_else(|| format!("unexpected site {}", s.id))?;
        let got = site_text(st, s)?;
        let (g, v, p) = site_parts(&got)?;
        let (eg, ev, ep) = site_parts(exp)?;
        let prop = correction.filter(|(id, _)| *id == s.id).map_or(ep, |(_, prop)| prop);
        if !same_scope(st, g, eg) || v != ev || !same_prop(st, p, prop) {
            return Err(format!("site differs: expected {exp} (kernel proposition {prop}), got {got}"));
        }
    }
    if !by_id.is_empty() {
        return Err(format!("missing sites {:?}", by_id.keys()));
    }
    Ok(())
}

/// A certificate read as `check_certificate` reads it, for the audit's tools
/// (close.rs, steps.rs, tptp.rs): its lines, the store, the environment, the statement,
/// the logic and the origin of its term.
pub(crate) struct Loaded<'a> {
    pub(crate) data: Certificate<'a>,
    pub(crate) st: Store,
    pub(crate) env: Env,
    pub(crate) header: Header,
    pub(crate) logic: Logic,
    pub(crate) origin: Origin,
}

pub(crate) fn load(text: &str, fallback_origin: Origin) -> R<Loaded<'_>> {
    let data = Certificate::parse(text)?;
    let mut st = Store::new();
    let mut env = Env::new();
    for line in &data.declarations {
        declare(&mut st, &mut env, line)?;
    }
    let header = header(&mut st, &mut env, data.get("statement")?)?;
    let (classical, minimal) = data.get("logic")?.split_once(' ').ok_or("ill-formed logic")?;
    let logic = Logic {
        classical: match classical {
            "lk" => true,
            "lj" => false,
            _ => return Err("unknown logic".into()),
        },
        minimal: match minimal {
            "minimal" => true,
            "full" => false,
            _ => return Err("unknown mode".into()),
        },
    };
    let side = match data.get("side")? {
        "proof" => Side::Right,
        "refutation" => Side::Left,
        _ => return Err("invalid side".into()),
    };
    if side != header.side {
        return Err("side disagrees with statement".into());
    }
    let origin = match data.fields.get("term-origin").copied() {
        Some("fellowship") => Origin::Fellowship,
        Some("caller") => Origin::Caller,
        None => fallback_origin,
        _ => return Err("invalid term-origin".into()),
    };
    Ok(Loaded { data, st, env, header, logic, origin })
}

/// The wrapper's direct type check (PLAN 4.4, M5): a certificate without a verdict whose term
/// the caller wrote (`term-origin caller`), checked as `check_certificate` checks a sent term.
/// Returns the kernel's verdict in a certificate's words (`accepted strict`, `accepted`,
/// `refused CODE at PATH`) and its sites as site lines.  `Err` when the certificate cannot be
/// read: a declaration or the statement refused, or a term that is not read.
pub fn check_direct(text: &str) -> R<(String, Vec<String>)> {
    let Loaded { data, mut st, env, header, logic, .. } = load(text, Origin::Caller)?;
    let statement = Statement { env: &env, logic, side: header.side, prop: header.prop, refs: &header.refs };
    let result = evaluate(&mut st, &statement, data.get("term")?, Origin::Caller)?;
    match result {
        Ok(sites) => {
            let verdict = if sites.is_empty() && header.refs.is_empty() { "accepted strict" } else { "accepted" };
            let lines: R<Vec<String>> = sites.iter().map(|s| site_text(&st, s)).collect();
            Ok((verdict.to_owned(), lines?))
        }
        Err(r) => {
            let path = r.path.iter().map(u32::to_string).collect::<Vec<_>>().join(".");
            Ok((format!("refused {} at {}", code(&r.error), if path.is_empty() { "root" } else { &path }), Vec::new()))
        }
    }
}

/// The size of a certificate's term: its nodes as the reader reads them (binders, commands,
/// applications, pairs, destructors, sites and leaves), without checking it.  The audit bounds
/// the terms the Fellowship check takes on by it (kernel/PLAN.md §7, G7 condition 2).
pub fn term_size(text: &str) -> R<usize> {
    let data = Certificate::parse(text)?;
    let refutation = data.get("side")? == "refutation";
    let mut st = Store::new();
    let ast = parse_proof_term(&mut st, data.get("term")?, Some(refutation)).map_err(|e| format!("proof term: {e:?}"))?;
    let mut count = 0usize;
    let mut terms: Vec<&crate::syntax::Term> = Vec::new();
    let mut ctxs: Vec<&crate::syntax::Ctx> = Vec::new();
    match &ast {
        crate::syntax::ProofTerm::Term(t) => terms.push(t),
        crate::syntax::ProofTerm::Ctx(e) => ctxs.push(e),
    }
    while !terms.is_empty() || !ctxs.is_empty() {
        if let Some(t) = terms.pop() {
            count += 1;
            use crate::syntax::Term as T;
            match t {
                T::Mu(_, _, c) => {
                    terms.push(&c.term);
                    ctxs.push(&c.ctx);
                }
                T::Lambda(_, _, b) | T::Pair(_, b) => terms.push(b),
                T::Sonc(e, b) => {
                    ctxs.push(e);
                    terms.push(b);
                }
                T::Goal(_) | T::Deleg(_) | T::Leaf(_) | T::TrueIntro => {}
            }
        }
        if let Some(e) = ctxs.pop() {
            count += 1;
            use crate::syntax::Ctx as C;
            match e {
                C::MuTilde(_, _, c) => {
                    terms.push(&c.term);
                    ctxs.push(&c.ctx);
                }
                C::CoLambda(_, _, b) | C::ConsFo(_, b) | C::Destruct(_, _, b) => ctxs.push(b),
                C::Cons(t, b) => {
                    terms.push(t);
                    ctxs.push(b);
                }
                C::Laog(_) | C::Geled(_) | C::Leaf(_) | C::FalseElim => {}
            }
        }
    }
    Ok(count)
}

pub fn check_certificate(text: &str, fallback_origin: Origin) -> R<String> {
    let data = Certificate::parse(text)?;
    let _id = data.get("id")?;
    let v = data.get("verdict")?;
    let recorded_outside = v.split_whitespace().take(2).eq(["refused", "Outside_fragment"]);
    let mut st = Store::new();
    let mut env = Env::new();
    // A listed divergence of the environment (`environment-divergence D-NN refused CODE`):
    // Fellowship accepted a declaration or the statement that the kernel refuses by the
    // author's decision (D-05, D-06, D-08, D-20; plan item 37).  The kernel must refuse
    // exactly there, with that code; the term is then not checked.
    let listed = data
        .fields
        .get("environment-divergence")
        .map(|f| match f.split_whitespace().collect::<Vec<_>>().as_slice() {
            [d, "refused", code] if d.starts_with("D-") => Ok((*d, *code)),
            _ => Err(format!("invalid environment-divergence {f}")),
        })
        .transpose()?;
    let built = data
        .declarations
        .iter()
        .try_for_each(|line| declare(&mut st, &mut env, line))
        .and_then(|()| header(&mut st, &mut env, data.get("statement")?));
    let header = match (built, listed) {
        (Ok(h), None) => h,
        // A declaration or the statement itself refused (D-20: a quantifier over propositions,
        // predicates or sorts is not written at all): the certificate's refusal, if the code is
        // the recorded one.
        (Err(e), None) if v.strip_prefix("refused ").is_some_and(|c| {
            e.starts_with(&format!("{} (", c.split_whitespace().next().unwrap_or("")))
        }) =>
        {
            return Ok(format!("refused {} at the environment", e.split(' ').next().unwrap_or("")));
        }
        (Err(e), None) => return Err(e),
        (Err(e), Some((d, code))) if e.starts_with(&format!("{code} (")) => {
            return Ok(format!("environment refused {code}, Fellowship {v}, divergence {d}"));
        }
        (Err(e), Some((d, code))) => return Err(format!("{d}: expected the environment refused with {code}, got {e}")),
        (Ok(_), Some((d, code))) => return Err(format!("{d}: expected the environment refused with {code}, it was accepted")),
    };
    let (logic, mode) = data.get("logic")?.split_once(' ').ok_or("ill-formed logic")?;
    let logic = Logic {
        classical: match logic {
            "lk" => true,
            "lj" => false,
            _ => return Err("unknown logic".into()),
        },
        minimal: match mode {
            "minimal" => true,
            "full" => false,
            _ => return Err("unknown mode".into()),
        },
    };
    let side = match data.get("side")? {
        "proof" => Side::Right,
        "refutation" => Side::Left,
        _ => return Err("invalid side".into()),
    };
    if side != header.side {
        return Err("side disagrees with statement".into());
    }
    let statement = Statement { env: &env, logic, side, prop: header.prop, refs: &header.refs };
    let origin = match data.fields.get("term-origin").copied() {
        Some("fellowship") => Origin::Fellowship,
        Some("caller") => Origin::Caller,
        None => fallback_origin,
        _ => return Err("invalid term-origin".into()),
    };
    let divergence = data.fields.get("divergence").copied();
    let result = evaluate(&mut st, &statement, data.get("term")?, origin)?;
    // At a declared divergence the step engine builds its own annotations.
    // The recorded term retains Fellowship's, so the kernel can refuse it earlier.
    let term_verdict = data.fields.get("term-verdict").copied();
    let correction = data
        .fields
        .get("term-site-prop")
        .map(|line| line.split_once(' ').ok_or("invalid term-site-prop"))
        .transpose()?;
    if (term_verdict.is_some() || correction.is_some()) && divergence.is_none() {
        return Err("a distinct term expectation requires a listed divergence".into());
    }
    if term_verdict.is_some() && !(v.starts_with("refused ") && v.contains(" at step ") && result.is_err()) {
        return Err("term-verdict must preserve the recorded refusal".into());
    }
    if let Some((id, _)) = correction {
        if !data.sites.iter().any(|line| line.split_whitespace().next() == Some(id)) {
            return Err(format!("term-site-prop names absent site {id}"));
        }
    }
    let mut reported = if let Some(fragment) = data.fields.get("fragment") {
        let tokens: Vec<_> = fragment.split_whitespace().collect();
        if !matches!(tokens.as_slice(), ["outside", "conjunction" | "disjunction", "at", "step", n] if n.parse::<u32>().is_ok_and(|i|i>0))
            || !matches!(v, "accepted" | "accepted strict")
        {
            return Err(format!("invalid fragment classification {fragment} for {v}"));
        }
        let refusal = outcome(&result, &header.refs, "refused Outside_fragment")?;
        format!("{fragment}, Fellowship {v}, kernel {refusal}")
    } else if recorded_outside {
        let refusal = outcome(&result, &header.refs, "refused Outside_fragment")?;
        format!("outside fragment, kernel {refusal}")
    } else {
        outcome(&result, &header.refs, term_verdict.unwrap_or(v))?
    };
    if term_verdict.is_some() {
        reported.push_str(&format!(", steps {v}"));
    }
    if let Ok(ref sites) = result {
        compare_sites(&mut st, sites, &data.sites, correction)?;
    }
    match (data.fields.get("sent-term-kernel"), data.fields.get("sent-verdict")) {
        (Some(t), Some(v)) => {
            let sent = evaluate(&mut st, &statement, t, Origin::Caller)?;
            // a decided divergence (`sent-divergence D-NN VERDICT`): the kernel's verdict on the
            // sent term differs from Fellowship's recorded one by the author's decision
            let (expected, decided) = match data.fields.get("sent-divergence") {
                Some(f) => match f.split_once(' ') {
                    Some((d, verdict)) if d.starts_with("D-") => (verdict, Some(d)),
                    _ => return Err(format!("invalid sent-divergence {f}")),
                },
                None => (*v, None),
            };
            let verdict = outcome(&sent, &header.refs, expected).map_err(|why| format!("sent term: {why}"))?;
            reported.push_str(&format!(", sent {verdict}"));
            if let Some(d) = decided {
                reported.push_str(&format!(" (Fellowship {v}, divergence {d})"));
            }
        }
        (None, None) => {}
        _ => return Err("incomplete sent-term-kernel/sent-verdict pair".into()),
    }
    if let Some(d) = divergence {
        reported.push_str(&format!(", divergence {d}"))
    }
    Ok(reported)
}

#[cfg(test)]
mod size_tests {
    #[test]
    fn a_term_is_counted_node_by_node() -> Result<(), String> {
        let cert = "aida-certificate 1\nid t\nlogic lk full\ndeclare A : bool.\nstatement theorem t : (A -> A).\nside proof\nterm-origin caller\nterm \\x:A.x\nverdict accepted strict\n";
        assert_eq!(super::term_size(cert)?, 2);
        let cert = cert.replace("term \\x:A.x", "term \\x:A.;:a:A.<x:A:a>");
        assert_eq!(super::term_size(&cert)?, 4);
        Ok(())
    }
}
