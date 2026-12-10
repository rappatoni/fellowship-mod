//! Closing a certificate for the audit's Rocq and Vampire legs (kernel/PLAN.md §7, G0
//! amendments 1 and 3, plan item 12).  Not part of the checker: the kernel checks the
//! closed certificate like any other, and a closing it refuses is "closing failed".
//!
//! The closed certificate states the same thing with nothing left open:
//! - every open site becomes the use of a fresh declared axiom stating its sequent: the
//!   site's first-order variables universally quantified (oldest outermost), its visible
//!   hypotheses as premises (oldest first), its proposition, or, for a site on the left,
//!   its proposition implying `false`; its conclusions are left out (G0 amendment 3).
//!   A site on the right becomes `μk:P.<site:A:v…*h…*k>`, a site on the left
//!   `μ'x:P.<site:A:v…*h…*x*_F_>`;
//! - every denial `d : P` becomes the axiom `den_d : P -> false`, and a leaf naming the
//!   denial (no visible conclusion of that name) becomes `μ'y:P.<den_d:P->false:y*_F_>`;
//! - every discourse referent becomes a declared constant of its sort;
//! - a refutation `e` of `P` becomes the proof `λz:P.μk:false.<z:P:e>` of `P -> false`;
//! - an axiom declared twice keeps only the declaration in force (D-08).
//!
//! The closing of a site on the left and of a denial uses `_F_`; in minimal logic the
//! closed certificate is stated in full logic, a weaker check, and says so in a comment.

use std::collections::HashMap;
use std::fmt::Write as _;

use aida_kernel::{
    check_statement, subst, term_subst, BinOp, Body, Cmd, Ctx, FoTerm, Name, Prop, PropId, Quantifier, Side, Site,
    SiteKind, Store, Term, TermId,
};

use crate::cert::{code, load};
use crate::elaborate::{elaborate, Explicit, Statement};
use crate::print::{self, Commands};
use crate::root::Origin;
use crate::syntax;

type R<T> = Result<T, String>;

fn kernel(e: aida_kernel::Error) -> String {
    format!("{} ({e:?})", code(&e))
}

/// A name never used in the store: `base`, `base_2`, `base_3`, …
fn fresh(st: &mut Store, base: &str) -> R<Name> {
    let mut candidate = base.to_owned();
    let mut k = 2u64;
    while st.find_name(&candidate).is_some() {
        candidate = format!("{base}_{k}");
        k += 1;
    }
    st.name(&candidate).map_err(kernel)
}

/// The text of a name in a word Fellowship's lexer reads (letters, digits, `_`).
fn word(text: &str) -> String {
    text.chars().map(|c| if c.is_ascii_alphanumeric() { c } else { '_' }).collect()
}

/// Conclusions in scope, by name only: as the checker's, with `lj`'s floor.
#[derive(Default)]
struct Conclusions {
    names: Vec<Name>,
    index: HashMap<Name, Vec<usize>>,
    floor: usize,
}

impl Conclusions {
    fn visible(&self, n: Name) -> bool {
        self.index.get(&n).and_then(|v| v.last()).is_some_and(|&i| i >= self.floor)
    }
}

struct Closer<'a> {
    st: &'a mut Store,
    classical: bool,
    affine: Name,
    renames: Vec<(Name, TermId)>,
    sites: HashMap<String, Site>,
    denials: HashMap<Name, (Name, PropId)>,
    declarations: Vec<String>,
    ccls: Conclusions,
    uses_false_elim: bool,
}

impl Closer<'_> {
    fn prop(&mut self, p: PropId) -> R<PropId> {
        let mut p = p;
        for &(r, c) in &self.renames {
            p = subst(self.st, p, r, c).map_err(kernel)?;
        }
        Ok(p)
    }

    fn term_id(&mut self, t: TermId) -> R<TermId> {
        let mut t = t;
        for &(r, c) in &self.renames {
            t = term_subst(self.st, t, r, c).map_err(kernel)?;
        }
        Ok(t)
    }

    fn is_referent(&self, n: Name) -> bool {
        self.renames.iter().any(|&(r, _)| r == n)
    }

    fn imp(&mut self, a: PropId, b: PropId) -> R<PropId> {
        self.st.prop(Prop::Bin(BinOp::Imp, a, b)).map_err(kernel)
    }

    fn falsity(&mut self) -> R<PropId> {
        self.st.falsity().map_err(kernel)
    }

    fn with_ccl<T>(&mut self, x: Name, f: impl FnOnce(&mut Self) -> R<T>) -> R<T> {
        if x == self.affine {
            return f(self);
        }
        self.ccls.index.entry(x).or_default().push(self.ccls.names.len());
        self.ccls.names.push(x);
        let r = f(self);
        self.ccls.names.pop();
        if let Some(v) = self.ccls.index.get_mut(&x) {
            v.pop();
        }
        r
    }

    fn dropped<T>(&mut self, f: impl FnOnce(&mut Self) -> R<T>) -> R<T> {
        if self.classical {
            return f(self);
        }
        let floor = self.ccls.floor;
        self.ccls.floor = self.ccls.names.len();
        let r = f(self);
        self.ccls.floor = floor;
        r
    }

    /// The axiom stating a site's sequent, declared, and the context applying it to the
    /// site's variables and hypotheses, ending in `tail`.
    fn site_axiom(&mut self, id: &str, tail: Ctx) -> R<(Name, PropId, PropId, Ctx)> {
        let site = self.sites.get(id).cloned().ok_or_else(|| format!("no sequent for site {id}"))?;
        let p = self.prop(site.prop)?;
        let mut statement = match site.side {
            Side::Right => p,
            Side::Left => {
                let f = self.falsity()?;
                self.imp(p, f)?
            }
        };
        let mut ctx = tail;
        // newest first: the oldest ends outermost, in the axiom and in the context
        for &(h, hp) in &site.hyps {
            let hp = self.prop(hp)?;
            statement = self.imp(hp, statement)?;
            ctx = Ctx::Cons(Box::new(Term::Var(h)), Box::new(ctx));
        }
        let vars: Vec<(Name, aida_kernel::SortId)> =
            site.vars.iter().filter(|(v, _)| !self.is_referent(*v)).copied().collect();
        for (v, s) in vars {
            statement = self.st.prop(Prop::Quant(Quantifier::Forall, vec![v], s, statement)).map_err(kernel)?;
            let var = self.st.term(FoTerm::Sym(v)).map_err(kernel)?;
            ctx = Ctx::ConsFo(var, Box::new(ctx));
        }
        let axiom = fresh(self.st, &format!("site_{}", word(id)))?;
        let line = format!(
            "declare {} : ({}).",
            self.st.text(axiom).map_err(kernel)?,
            print::prop_command(self.st, statement).map_err(kernel)?
        );
        self.declarations.push(line);
        Ok((axiom, p, statement, ctx))
    }

    fn site_term(&mut self, id: &str) -> R<Term> {
        let k = fresh(self.st, &format!("k_site_{}", word(id)))?;
        let (axiom, p, statement, ctx) = self.site_axiom(id, Ctx::Var(k))?;
        Ok(Term::Mu(k, p, Box::new(Cmd { term: Term::Var(axiom), formula: statement, ctx })))
    }

    fn site_ctx(&mut self, id: &str) -> R<Ctx> {
        let x = fresh(self.st, &format!("x_site_{}", word(id)))?;
        self.uses_false_elim = true;
        let tail = Ctx::Cons(Box::new(Term::Var(x)), Box::new(Ctx::FalseElim));
        let (axiom, p, statement, ctx) = self.site_axiom(id, tail)?;
        Ok(Ctx::MuTilde(x, p, Box::new(Cmd { term: Term::Var(axiom), formula: statement, ctx })))
    }

    fn denial_leaf(&mut self, axiom: Name, p: PropId) -> R<Ctx> {
        let y = fresh(self.st, "y_denial")?;
        self.uses_false_elim = true;
        let f = self.falsity()?;
        let formula = self.imp(p, f)?;
        let ctx = Ctx::Cons(Box::new(Term::Var(y)), Box::new(Ctx::FalseElim));
        Ok(Ctx::MuTilde(y, p, Box::new(Cmd { term: Term::Var(axiom), formula, ctx })))
    }

    fn term(&mut self, t: &Term) -> R<Term> {
        Ok(match t {
            Term::Var(x) => Term::Var(*x),
            Term::Mu(x, a, cmd) => {
                let (a, formula) = (self.prop(*a)?, self.prop(cmd.formula)?);
                let x = *x;
                let term = if self.classical {
                    self.with_ccl(x, |c| c.term(&cmd.term))?
                } else {
                    self.dropped(|c| c.term(&cmd.term))?
                };
                let ctx = self.with_ccl(x, |c| c.ctx(&cmd.ctx))?;
                Term::Mu(x, a, Box::new(Cmd { term, formula, ctx }))
            }
            Term::Lam(x, a, b) => Term::Lam(*x, self.prop(*a)?, Box::new(self.term(b)?)),
            Term::LamFo(x, s, b) => Term::LamFo(*x, *s, Box::new(self.term(b)?)),
            Term::Sub(e, t) => Term::Sub(Box::new(self.ctx(e)?), Box::new(self.term(t)?)),
            Term::Pair(u, t) => Term::Pair(self.term_id(*u)?, Box::new(self.term(t)?)),
            Term::TrueIntro => Term::TrueIntro,
            Term::Site(_, id) => self.site_term(id)?,
        })
    }

    fn ctx(&mut self, e: &Ctx) -> R<Ctx> {
        Ok(match e {
            Ctx::Var(x) => match self.denials.get(x).copied() {
                Some((axiom, p)) if !self.ccls.visible(*x) => self.denial_leaf(axiom, p)?,
                _ => Ctx::Var(*x),
            },
            Ctx::MuTilde(x, a, cmd) => {
                let (a, formula) = (self.prop(*a)?, self.prop(cmd.formula)?);
                let term = self.dropped(|c| c.term(&cmd.term))?;
                let ctx = self.ctx(&cmd.ctx)?;
                Ctx::MuTilde(*x, a, Box::new(Cmd { term, formula, ctx }))
            }
            Ctx::Cons(t, e) => {
                let t = self.dropped(|c| c.term(t))?;
                Ctx::Cons(Box::new(t), Box::new(self.ctx(e)?))
            }
            Ctx::ConsFo(u, e) => Ctx::ConsFo(self.term_id(*u)?, Box::new(self.ctx(e)?)),
            Ctx::CoLam(x, a, b) => {
                let (x, a) = (*x, self.prop(*a)?);
                let b = self.dropped(|c| c.with_ccl(x, |c| c.ctx(b)))?;
                Ctx::CoLam(x, a, Box::new(b))
            }
            Ctx::Destruct(x, s, b) => Ctx::Destruct(*x, *s, Box::new(self.ctx(b)?)),
            Ctx::FalseElim => Ctx::FalseElim,
            Ctx::Site(_, id) => self.site_ctx(id)?,
        })
    }
}

// -- explicit terms as text (the kernel's syntax) ------------------------------------------

pub(crate) fn syntax_term(t: &Term) -> syntax::Term {
    match t {
        Term::Var(x) => syntax::Term::Leaf(*x),
        Term::Mu(x, a, c) => syntax::Term::Mu(*x, *a, Box::new(syntax_cmd(c))),
        Term::Lam(x, a, b) => syntax::Term::Lambda(*x, syntax::Annot::Prop(*a), Box::new(syntax_term(b))),
        Term::LamFo(x, s, b) => syntax::Term::Lambda(*x, syntax::Annot::Sort(*s), Box::new(syntax_term(b))),
        Term::Sub(e, t) => syntax::Term::Sonc(Box::new(syntax_ctx(e)), Box::new(syntax_term(t))),
        Term::Pair(u, t) => syntax::Term::Pair(*u, Box::new(syntax_term(t))),
        Term::TrueIntro => syntax::Term::TrueIntro,
        Term::Site(SiteKind::Obligation, id) => syntax::Term::Goal(id.clone()),
        Term::Site(SiteKind::Delegation, id) => syntax::Term::Deleg(id.clone()),
    }
}

pub(crate) fn syntax_ctx(e: &Ctx) -> syntax::Ctx {
    match e {
        Ctx::Var(x) => syntax::Ctx::Leaf(*x),
        Ctx::MuTilde(x, a, c) => syntax::Ctx::MuTilde(*x, *a, Box::new(syntax_cmd(c))),
        Ctx::Cons(t, e) => syntax::Ctx::Cons(Box::new(syntax_term(t)), Box::new(syntax_ctx(e))),
        Ctx::ConsFo(u, e) => syntax::Ctx::ConsFo(*u, Box::new(syntax_ctx(e))),
        Ctx::CoLam(x, a, b) => syntax::Ctx::CoLambda(*x, *a, Box::new(syntax_ctx(b))),
        Ctx::Destruct(x, s, b) => syntax::Ctx::Destruct(*x, *s, Box::new(syntax_ctx(b))),
        Ctx::FalseElim => syntax::Ctx::FalseElim,
        Ctx::Site(SiteKind::Obligation, id) => syntax::Ctx::Laog(id.clone()),
        Ctx::Site(SiteKind::Delegation, id) => syntax::Ctx::Geled(id.clone()),
    }
}

fn syntax_cmd(c: &Cmd) -> syntax::Command {
    syntax::Command { term: syntax_term(&c.term), formula: Some(c.formula), ctx: syntax_ctx(&c.ctx) }
}

/// An explicit proof in the kernel's syntax.
pub(crate) fn proof_text(st: &Store, t: &Term) -> R<String> {
    print::proof_term(st, &syntax::ProofTerm::Term(syntax_term(t)), Commands::Kernel).map_err(kernel)
}

/// The name of a statement line (`theorem t : …`, `antitheorem t : …`).
pub(crate) fn statement_name(line: &str) -> R<&str> {
    let rest = line.split_once(' ').map(|(_, r)| r.trim_start()).ok_or("ill-formed statement")?;
    let end = rest.find(|c: char| c.is_whitespace() || c == ':' || c == '[').unwrap_or(rest.len());
    rest.get(..end).filter(|n| !n.is_empty()).ok_or_else(|| "ill-formed statement".to_owned())
}

/// The closed certificate of an accepted one (module comment).  `Err` when the kernel
/// does not accept the certificate's term, or the closing cannot be built.
pub fn close_certificate(text: &str, fallback_origin: Origin) -> R<String> {
    // the closed certificate goes to Fellowship: one quantifier per name (D-02)
    print::nested(|| close_certificate_nested(text, fallback_origin))
}

fn close_certificate_nested(text: &str, fallback_origin: Origin) -> R<String> {
    let loaded = load(text, fallback_origin)?;
    let (data, mut st, env, header, logic, origin) =
        (loaded.data, loaded.st, loaded.env, loaded.header, loaded.logic, loaded.origin);
    let statement = Statement { env: &env, logic, side: header.side, prop: header.prop, refs: &header.refs };
    let term = data.get("term")?;
    let ast = crate::parse_proof_term(&mut st, term, Some(header.side == Side::Left))
        .map_err(|e| format!("proof term: {e:?}"))?;
    let explicit =
        elaborate(&mut st, &statement, &ast, origin).map_err(|r| format!("not accepted: {}", code(&r.error)))?;
    let (body, path) = match &explicit {
        Explicit::Proof(t, p) => (Body::Proof(t), p.clone()),
        Explicit::Refutation(e, p) => (Body::Refutation(e), p.clone()),
    };
    let sites = check_statement(&mut st, &env, logic, header.prop, &header.refs, body, path)
        .map_err(|r| format!("not accepted: {}", code(&r.error)))?;
    let affine = st.name("_").map_err(kernel)?;
    // the declarations without the denials; an axiom declared again replaces the first
    // silently (D-08), so only the one in force is kept (Rocq refuses a name twice)
    let mut declarations: Vec<String> = Vec::new();
    let axiom_name = |l: &str| -> Option<String> {
        let rest = l.strip_prefix("declare ")?;
        let (name, body) = rest.split_once(':')?;
        body.trim_start().starts_with('(').then(|| name.trim().to_owned())
    };
    for (i, line) in data.declarations.iter().enumerate() {
        if !line.starts_with("declare ") {
            continue;
        }
        if let Some(name) = axiom_name(line) {
            let replaced =
                data.declarations.iter().skip(i + 1).any(|l| axiom_name(l).as_deref() == Some(name.as_str()));
            if replaced {
                continue;
            }
        }
        declarations.push((*line).to_owned());
    }
    // referents become constants
    let mut renames = Vec::new();
    for &(r, s) in &header.refs {
        let text = st.text(r).map_err(kernel)?.to_owned();
        let kind = if text.starts_with('?') { "refq" } else { "refb" };
        let c = fresh(&mut st, &format!("{kind}_{}", word(text.get(1..).unwrap_or(""))))?;
        declarations.push(format!(
            "declare {} : {}.",
            st.text(c).map_err(kernel)?,
            print::sort_command(&st, s).map_err(kernel)?
        ));
        let c = st.term(FoTerm::Sym(c)).map_err(kernel)?;
        renames.push((r, c));
    }
    // denials become axioms of their negation
    let mut denials = HashMap::new();
    let mut mox: Vec<(Name, PropId)> = env.mox.iter().map(|(&n, &p)| (n, p)).collect();
    mox.sort_by_key(|&(n, _)| st.text(n).map(str::to_owned).unwrap_or_default());
    for (d, p) in mox {
        let base = format!("den_{}", word(st.text(d).map_err(kernel)?));
        let axiom = fresh(&mut st, &base)?;
        let f = st.falsity().map_err(kernel)?;
        let negation = st.prop(Prop::Bin(BinOp::Imp, p, f)).map_err(kernel)?;
        declarations.push(format!(
            "declare {} : ({}).",
            st.text(axiom).map_err(kernel)?,
            print::prop_command(&st, negation).map_err(kernel)?
        ));
        denials.insert(d, (axiom, p));
    }
    let mut closer = Closer {
        st: &mut st,
        classical: logic.classical,
        affine,
        renames,
        sites: sites.into_iter().map(|s| (s.id.clone(), s)).collect(),
        denials,
        declarations: Vec::new(),
        ccls: Conclusions::default(),
        uses_false_elim: false,
    };
    let goal = closer.prop(header.prop)?;
    let (closed_statement, closed_body) = match &explicit {
        Explicit::Proof(t, _) => (goal, closer.term(t)?),
        Explicit::Refutation(e, _) => {
            let e = closer.ctx(e)?;
            let z = fresh(closer.st, "z_refuted")?;
            let k = fresh(closer.st, "k_refuted")?;
            let f = closer.falsity()?;
            let body = Term::Lam(
                z,
                goal,
                Box::new(Term::Mu(k, f, Box::new(Cmd { term: Term::Var(z), formula: goal, ctx: e }))),
            );
            (closer.imp(goal, f)?, body)
        }
    };
    let site_declarations = std::mem::take(&mut closer.declarations);
    let weakened = logic.minimal && closer.uses_false_elim;
    let mut out = String::new();
    let _ = writeln!(out, "aida-certificate 1");
    let _ = writeln!(out, "id {}-closed", data.get("id")?);
    if weakened {
        let _ = writeln!(out, "# closed in full logic: _F_ closes a site on the left or a denial (a weaker check)");
    }
    let _ = writeln!(
        out,
        "logic {} {}",
        if logic.classical { "lk" } else { "lj" },
        if logic.minimal && !weakened { "minimal" } else { "full" }
    );
    for line in declarations.iter().chain(site_declarations.iter()) {
        let _ = writeln!(out, "{line}");
    }
    let name = statement_name(data.get("statement")?)?;
    let _ = writeln!(
        out,
        "statement theorem {}_closed : ({}).",
        word(name),
        print::prop_command(&st, closed_statement).map_err(kernel)?
    );
    let _ = writeln!(out, "side proof");
    let _ = writeln!(out, "term-origin caller");
    let _ = writeln!(out, "term {}", proof_text(&st, &closed_body)?);
    let _ = writeln!(out, "verdict accepted strict");
    Ok(out)
}
