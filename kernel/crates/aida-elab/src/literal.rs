//! The certificate the audit hands to Fellowship (kernel/reviews/P37-review.md, condition 2).
//!
//! By the author's decisions of 2026-12-09 (kernel/PLAN.md item 37) the kernel closes a leaf
//! whose proposition is the expected one up to the names of bound variables (D-01), and a
//! quantifier binds one name (D-02).  Fellowship compares leaves literally and reads
//! `forall x,y:S` as one quantifier over two names, so the original certificate would be
//! refused by it although the kernel is right.  The certificate written here says the same
//! for Fellowship:
//! - every proposition is printed with one quantifier per name (`print::nested`);
//! - every annotation of the explicit term is the proposition the checker expects there (the
//!   checker binds the expected proposition, never the annotation, so nothing changes);
//! - a leaf whose proposition differs from the expected one in bound names only is replaced by
//!   its η-expansion through the quantifier and implication rules, so that every leaf is
//!   literal: for `x : forall y:S, P` against `forall z:S, P'`,
//!   `\v:S.;:a:P'[v].<x : forall y:S,P : v*;:'h:P[v].<η(h) : P'[v] : a>>`, and likewise for
//!   `exists` (a destructor and a pair) and `->` (an abstraction and an application).
//!
//! A difference in bound names below a conjunction, a disjunction or a subtraction has no
//! such expansion (no rule decomposes the first two, SPEC A.1 decision 9; the third's rule
//! hides the conclusion in lj): then [`UNEXPANDABLE`] is returned and the audit logs the
//! Fellowship check as not done.  A leaf or annotation whose proposition is not the expected
//! one even up to bound names (only a wrong kernel accepts it) is left as it is, so Fellowship
//! refuses it and the audit raises its alarm.  The rewritten term is checked again by the kernel, and a
//! second pass confirms that no leaf or annotation differs any more.
//!
//! AI-written (Claude Opus 5.5), 2026-12-10.

use std::collections::BTreeSet;

use aida_kernel::{
    alpha_eq, check_statement, inst, BinOp, Body, Cmd, Ctx, Env, Error, FoTerm, Logic, Name, Prop, PropId, Quantifier,
    Side, Store, Term,
};

use crate::cert::{code, load, site_text};
use crate::commands::{parse_command, Arg};
use crate::elaborate::{elaborate, Explicit, Statement};
use crate::print::{self, Commands};
use crate::root::Origin;

type R<T> = Result<T, String>;

/// The reason when a difference in bound names cannot be spelled out for Fellowship.
pub const UNEXPANDABLE: &str =
    "not checked by Fellowship: bound names (D-01) differ below a conjunction, disjunction or subtraction";

fn kernel(e: Error) -> String {
    format!("{e:?}")
}

struct Literal<'a> {
    st: &'a mut Store,
    env: &'a Env,
    logic: Logic,
    affine: Name,
    hyps: Vec<(Name, PropId)>,
    ccls: Vec<(Name, PropId)>,
    taken: BTreeSet<String>,
    counter: usize,
    /// leaves expanded and annotations replaced
    changes: usize,
    /// sameness up to bound names: `alpha_eq`, a wrong one in a test
    same: Same,
}

type Same = fn(&Store, PropId, PropId) -> Result<bool, Error>;

fn lookup(list: &[(Name, PropId)], x: Name) -> Option<PropId> {
    list.iter().rev().find(|(n, _)| *n == x).map(|&(_, p)| p)
}

impl Literal<'_> {
    fn fresh(&mut self, base: &str) -> R<Name> {
        loop {
            self.counter += 1;
            let text = format!("{base}{}", self.counter);
            if self.taken.insert(text.clone()) {
                return self.st.name(&text).map_err(kernel);
            }
        }
    }

    fn bin(&self, a: PropId, op: BinOp) -> R<(PropId, PropId)> {
        match self.st.prop_node(a).map_err(kernel)? {
            Prop::Bin(o, l, r) if *o == op => Ok((*l, *r)),
            _ => Err("the accepted term does not match its proposition".into()),
        }
    }

    fn instance(&mut self, a: PropId, u: aida_kernel::TermId) -> R<PropId> {
        inst(self.st, a, u).map_err(kernel)?.ok_or_else(|| "the accepted term does not match its quantifier".into())
    }

    /// The annotation, the expected proposition when the two differ in bound names only.
    fn annotation(&mut self, given: PropId, expected: PropId) -> R<PropId> {
        if given == expected || !(self.same)(self.st, given, expected).map_err(kernel)? {
            return Ok(given);
        }
        self.changes += 1;
        Ok(expected)
    }

    fn with<T>(list: fn(&mut Self) -> &mut Vec<(Name, PropId)>, me: &mut Self, x: Name, p: PropId,
               f: impl FnOnce(&mut Self) -> R<T>) -> R<T> {
        if x == me.affine {
            return f(me);
        }
        list(me).push((x, p));
        let r = f(me);
        list(me).pop();
        r
    }

    fn with_hyp<T>(&mut self, x: Name, p: PropId, f: impl FnOnce(&mut Self) -> R<T>) -> R<T> {
        Self::with(|m| &mut m.hyps, self, x, p, f)
    }

    fn with_ccl<T>(&mut self, x: Name, p: PropId, f: impl FnOnce(&mut Self) -> R<T>) -> R<T> {
        Self::with(|m| &mut m.ccls, self, x, p, f)
    }

    /// A proof of `a` from the proof `t` of `p`, `p` and `a` the same up to bound names.
    /// Anything else is left as it is, for Fellowship to judge (a wrong kernel's acceptance
    /// keeps its alarm).
    fn expand(&mut self, t: Term, p: PropId, a: PropId) -> R<Term> {
        if p == a || !(self.same)(self.st, p, a).map_err(kernel)? {
            return Ok(t);
        }
        match (self.st.prop_node(p).map_err(kernel)?.clone(), self.st.prop_node(a).map_err(kernel)?.clone()) {
            (Prop::Quant(q, _, s, _), Prop::Quant(q2, _, s2, _)) if q == q2 && s == s2 => {
                self.changes += 1;
                let v = self.fresh(if q == Quantifier::Forall { "etav" } else { "etaw" })?;
                let var = self.st.term(FoTerm::Sym(v)).map_err(kernel)?;
                let (pv, av) = (self.instance(p, var)?, self.instance(a, var)?);
                let (alpha, h) = (self.fresh("etac")?, self.fresh("etah")?);
                if q == Quantifier::Forall {
                    let inner = self.expand(Term::Var(h), pv, av)?;
                    let back = Ctx::MuTilde(h, pv, Box::new(Cmd { term: inner, formula: av, ctx: Ctx::Var(alpha) }));
                    let cut = Cmd { term: t, formula: p, ctx: Ctx::ConsFo(var, Box::new(back)) };
                    Ok(Term::LamFo(v, s, Box::new(Term::Mu(alpha, av, Box::new(cut)))))
                } else {
                    let inner = self.expand(Term::Var(h), pv, av)?;
                    let pair = Term::Pair(var, Box::new(inner));
                    let back = Ctx::MuTilde(h, pv, Box::new(Cmd { term: pair, formula: a, ctx: Ctx::Var(alpha) }));
                    let cut = Cmd { term: t, formula: p, ctx: Ctx::Destruct(v, s, Box::new(back)) };
                    Ok(Term::Mu(alpha, a, Box::new(cut)))
                }
            }
            (Prop::Bin(BinOp::Imp, p1, p2), Prop::Bin(BinOp::Imp, a1, a2)) => {
                self.changes += 1;
                let (h, k, alpha) = (self.fresh("etah")?, self.fresh("etah")?, self.fresh("etac")?);
                let arg = self.expand(Term::Var(h), a1, p1)?;
                let res = self.expand(Term::Var(k), p2, a2)?;
                let back = Ctx::MuTilde(k, p2, Box::new(Cmd { term: res, formula: a2, ctx: Ctx::Var(alpha) }));
                let cut = Cmd { term: t, formula: p, ctx: Ctx::Cons(Box::new(arg), Box::new(back)) };
                Ok(Term::Lam(h, a1, Box::new(Term::Mu(alpha, a2, Box::new(cut)))))
            }
            // the same connective without a rule to spell the renaming out by
            (Prop::Bin(o1, ..), Prop::Bin(o2, ..)) if o1 == o2 && o1 != BinOp::Imp => Err(UNEXPANDABLE.into()),
            // any other pair is not the same up to bound names (only a wrong sameness test says
            // so): left as it is, for Fellowship to refuse (P37 conditions review)
            _ => Ok(t),
        }
    }

    /// A refutation of `a` from the refutation `e` of `p`.
    fn expand_ctx(&mut self, e: Ctx, p: PropId, a: PropId) -> R<Ctx> {
        if p == a || !(self.same)(self.st, p, a).map_err(kernel)? {
            return Ok(e);
        }
        let h = self.fresh("etah")?;
        let proof = self.expand(Term::Var(h), a, p)?;
        Ok(Ctx::MuTilde(h, a, Box::new(Cmd { term: proof, formula: p, ctx: e })))
    }

    /// The checker's walk (aida-kernel check.rs), on a term it accepted.
    fn term(&mut self, t: &Term, a: PropId) -> R<Term> {
        Ok(match t {
            Term::Var(x) => {
                let found = lookup(&self.hyps, *x).or_else(|| self.env.thms.get(x).copied());
                let p = found.ok_or("a leaf of the accepted term is not found")?;
                self.expand(Term::Var(*x), p, a)?
            }
            Term::Mu(x, given, cmd) => {
                let given = self.annotation(*given, a)?;
                let (x, p) = (*x, cmd.formula);
                let term = if self.logic.classical {
                    self.with_ccl(x, a, |c| c.term(&cmd.term, p))?
                } else {
                    self.term(&cmd.term, p)?
                };
                let ctx = self.with_ccl(x, a, |c| c.ctx(&cmd.ctx, p))?;
                Term::Mu(x, given, Box::new(Cmd { term, formula: p, ctx }))
            }
            Term::Lam(x, given, body) => {
                let (a1, a2) = self.bin(a, BinOp::Imp)?;
                let given = self.annotation(*given, a1)?;
                let body = self.with_hyp(*x, a1, |c| c.term(body, a2))?;
                Term::Lam(*x, given, Box::new(body))
            }
            Term::Sub(e, t) => {
                let (a1, a2) = self.bin(a, BinOp::Minus)?;
                Term::Sub(Box::new(self.ctx(e, a2)?), Box::new(self.term(t, a1)?))
            }
            Term::LamFo(x, s, body) => {
                let var = self.st.term(FoTerm::Sym(*x)).map_err(kernel)?;
                let b = self.instance(a, var)?;
                Term::LamFo(*x, *s, Box::new(self.term(body, b)?))
            }
            Term::Pair(u, t) => {
                let b = self.instance(a, *u)?;
                Term::Pair(*u, Box::new(self.term(t, b)?))
            }
            Term::TrueIntro | Term::Site(..) => t.clone(),
        })
    }

    fn ctx(&mut self, e: &Ctx, a: PropId) -> R<Ctx> {
        Ok(match e {
            Ctx::Var(x) => {
                let found = lookup(&self.ccls, *x).or_else(|| self.env.mox.get(x).copied());
                let p = found.ok_or("a leaf of the accepted term is not found")?;
                self.expand_ctx(Ctx::Var(*x), p, a)?
            }
            Ctx::MuTilde(x, given, cmd) => {
                let given = self.annotation(*given, a)?;
                let (x, p) = (*x, cmd.formula);
                let (term, ctx) = self.with_hyp(x, a, |c| Ok((c.term(&cmd.term, p)?, c.ctx(&cmd.ctx, p)?)))?;
                Ctx::MuTilde(x, given, Box::new(Cmd { term, formula: p, ctx }))
            }
            Ctx::Cons(t, e) => {
                let (a1, a2) = self.bin(a, BinOp::Imp)?;
                Ctx::Cons(Box::new(self.term(t, a1)?), Box::new(self.ctx(e, a2)?))
            }
            Ctx::ConsFo(u, e) => {
                let b = self.instance(a, *u)?;
                Ctx::ConsFo(*u, Box::new(self.ctx(e, b)?))
            }
            Ctx::CoLam(x, given, body) => {
                let (a1, a2) = self.bin(a, BinOp::Minus)?;
                let given = self.annotation(*given, a2)?;
                let body = self.with_ccl(*x, a2, |c| c.ctx(body, a1))?;
                Ctx::CoLam(*x, given, Box::new(body))
            }
            Ctx::Destruct(x, s, body) => {
                let var = self.st.term(FoTerm::Sym(*x)).map_err(kernel)?;
                let b = self.instance(a, var)?;
                Ctx::Destruct(*x, *s, Box::new(self.ctx(body, b)?))
            }
            Ctx::FalseElim | Ctx::Site(..) => e.clone(),
        })
    }
}

/// A declaration or statement line with its proposition printed with one quantifier per name.
fn nested_line(line: &str) -> R<String> {
    let mut st = Store::new();
    let c = parse_command(&mut st, line).map_err(|e| format!("{e:?}: {line}"))?;
    let (ns, p) = match c.args.as_slice() {
        [Arg::LabeledProp(ns, p)] | [Arg::LabeledRefProp(ns, _, p)] => (ns, *p),
        _ => return Ok(line.to_owned()), // a sort declaration has no quantifier
    };
    let names: R<Vec<&str>> = ns.iter().map(|n| st.text(*n).map_err(kernel)).collect();
    // referents `[x:S]` are kept as written
    let after = line.split_once(':').map_or("", |(_, r)| r.trim_start());
    let refs = match after.strip_prefix('[').and_then(|r| r.split_once(']')) {
        Some((inside, _)) => format!("[{inside}] "),
        None => String::new(),
    };
    let prop = print::prop_command(&st, p).map_err(kernel)?;
    Ok(format!("{} {} : {refs}({prop}).", c.verb, names?.join(", ")))
}

/// The certificate for Fellowship (module documentation): its declarations, statement, term and
/// sites printed with one quantifier per name and, for an accepted certificate, the term with
/// every leaf and annotation literal.  `Err` with [`UNEXPANDABLE`] when a difference in bound
/// names cannot be spelled out.
pub fn fellowship_certificate(text: &str, fallback_origin: Origin) -> R<String> {
    print::nested(|| fellowship_certificate_nested(text, fallback_origin))
}

fn fellowship_certificate_nested(text: &str, fallback_origin: Origin) -> R<String> {
    let loaded = load(text, fallback_origin)?;
    let (data, mut st, env, header, logic, origin) =
        (loaded.data, loaded.st, loaded.env, loaded.header, loaded.logic, loaded.origin);
    let accepted = data.get("verdict").is_ok_and(|v| v.starts_with("accepted"));
    let statement = Statement { env: &env, logic, side: header.side, prop: header.prop, refs: &header.refs };
    let ast = crate::parse_proof_term(&mut st, data.get("term")?, Some(header.side == Side::Left))
        .map_err(|e| format!("proof term: {e:?}"))?;
    let (term, sites, origin_word) = if accepted {
        let explicit = elaborate(&mut st, &statement, &ast, origin).map_err(|r| format!("not accepted: {}", code(&r.error)))?;
        let affine = st.name("_").map_err(kernel)?;
        let taken: BTreeSet<String> = text
            .split(|c: char| !(c.is_alphanumeric() || c == '_' || c == '\''))
            .filter(|w| !w.is_empty())
            .map(str::to_owned)
            .collect();
        let mut lit = Literal {
            st: &mut st, env: &env, logic, affine, hyps: Vec::new(), ccls: Vec::new(), taken, counter: 0, changes: 0,
            same: alpha_eq,
        };
        let rewritten = match &explicit {
            Explicit::Proof(t, p) => Explicit::Proof(lit.term(t, header.prop)?, p.clone()),
            Explicit::Refutation(e, p) => Explicit::Refutation(lit.ctx(e, header.prop)?, p.clone()),
        };
        // a second pass changes nothing: every leaf and annotation is literal now
        lit.changes = 0;
        match &rewritten {
            Explicit::Proof(t, _) => drop(lit.term(t, header.prop)?),
            Explicit::Refutation(e, _) => drop(lit.ctx(e, header.prop)?),
        }
        if lit.changes != 0 {
            return Err("internal: the rewritten term still differs in bound names".into());
        }
        let (body, path) = match &rewritten {
            Explicit::Proof(t, p) => (Body::Proof(t), p.clone()),
            Explicit::Refutation(e, p) => (Body::Refutation(e), p.clone()),
        };
        let sites = check_statement(&mut st, &env, logic, header.prop, &header.refs, body, path)
            .map_err(|r| format!("internal: the rewritten term is refused: {}", code(&r.error)))?;
        let sites: R<Vec<String>> = sites.iter().map(|s| site_text(&st, s)).collect();
        let term = match &rewritten {
            Explicit::Proof(t, _) => print::explicit_term(&st, t, Commands::Kernel),
            Explicit::Refutation(e, _) => print::explicit_ctx(&st, e, Commands::Kernel),
        }
        .map_err(kernel)?;
        (term, sites?, "caller")
    } else if origin == Origin::Caller {
        let term = print::proof_term(&st, &ast, Commands::Kernel).map_err(kernel)?;
        (term, data.sites.iter().map(|s| (*s).to_owned()).collect(), "caller")
    } else {
        // a refused term of Fellowship's is its own text, written for its statement as written
        (data.get("term")?.to_owned(), data.sites.iter().map(|s| (*s).to_owned()).collect(), "fellowship")
    };
    let statement = if accepted || origin == Origin::Caller {
        nested_line(data.get("statement")?)?
    } else {
        data.get("statement")?.to_owned()
    };
    let mut out = vec!["aida-certificate 1".to_owned()];
    for field in ["id", "logic", "side"] {
        if let Ok(v) = data.get(field) {
            out.push(format!("{field} {v}"));
        }
    }
    out.push("# for Fellowship: one quantifier per name (D-02), every leaf literal (D-01)".into());
    for line in &data.declarations {
        out.push(nested_line(line)?);
    }
    out.push(format!("statement {statement}"));
    out.push(format!("term-origin {origin_word}"));
    out.push(format!("term {term}"));
    if let Ok(v) = data.get("verdict") {
        out.push(format!("verdict {v}"));
    }
    out.extend(sites.into_iter().map(|s| format!("site {s}")));
    Ok(out.join("\n") + "\n")
}

#[cfg(test)]
mod tests {
    //! A kernel whose sameness test always answers yes (the P37 conditions review): a leaf
    //! that differs otherwise than in bound names is left for Fellowship, never logged as not
    //! checked.
    #![allow(clippy::unwrap_used)]
    use super::*;

    fn always(_: &Store, _: PropId, _: PropId) -> Result<bool, Error> {
        Ok(true)
    }

    #[test]
    fn with_a_wrong_sameness_test_a_different_leaf_is_left_for_fellowship() {
        let mut st = Store::new();
        let env = Env::new();
        let affine = st.name("_").unwrap();
        let (a, b, x) = (st.name("A").unwrap(), st.name("B").unwrap(), st.name("x").unwrap());
        let (pa, pb) = (st.prop(Prop::Sym(a)).unwrap(), st.prop(Prop::Sym(b)).unwrap());
        let (and_ab, and_ba) =
            (st.prop(Prop::Bin(BinOp::And, pa, pb)).unwrap(), st.prop(Prop::Bin(BinOp::And, pb, pa)).unwrap());
        let imp = st.prop(Prop::Bin(BinOp::Imp, pa, pb)).unwrap();
        let logic = Logic { classical: true, minimal: false };
        let mut lit = Literal {
            st: &mut st, env: &env, logic, affine, hyps: Vec::new(), ccls: Vec::new(), taken: BTreeSet::new(),
            counter: 0, changes: 0, same: always,
        };
        assert_eq!(lit.expand(Term::Var(x), pa, pb).unwrap(), Term::Var(x));
        assert_eq!(lit.expand(Term::Var(x), imp, and_ab).unwrap(), Term::Var(x));
        assert_eq!(lit.changes, 0);
        // the same connective without a rule: not spelled out, by the right test as by this one
        assert_eq!(lit.expand(Term::Var(x), and_ab, and_ba).unwrap_err(), UNEXPANDABLE);
    }
}
