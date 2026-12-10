//! Parsers for Fellowship's languages (SPEC C.1, C.2, C.4).
//!
//! Propositions: loosest first, quantifiers (whose body extends as far as
//! possible and which may begin any operand), `-` (left), `->` (right),
//! `\/` (left), `/\` (left), `~`, application.  In [`Mode::Command`] an
//! application is written `P[u]` and `-` is only binary; in
//! [`Mode::Printed`] it is a juxtaposition `P u`, `P (f u)` (or `P [u]`),
//! and a prefix `-A` is the co-negation `true - A`.  Sorts group with `[ ]`,
//! printed sorts also with `( )`.
//!
//! Proof terms are read in two passes: an untyped tree, then the slot each
//! part stands in decides whether it is a term or a context, as in the
//! grammar of `core/ac/syntax.py`: `X*Y` is `e*t` in a term slot and `t*e`
//! (or `u*e`) in a context slot; a λ in a context slot is a co-abstraction.

use aida_kernel::{BinOp, Error, FoTerm, Name, Prop, PropId, Quantifier, Sort, SortId, Store, TermId};

use crate::lexer::{lex, LexError, Mode, Tok, Token, COMMAND_KEYWORDS};
use crate::print;
use crate::syntax::{Annot, Command, Ctx, ProofTerm, Term};

/// Why a text was not read.  `Lexical` carries the offending text, as
/// Fellowship's `Parse error: %s`; `Syntax` is its `syntactical analysis`.
#[derive(Clone, PartialEq, Eq, Debug)]
pub enum ParseError {
    Lexical { text: String, at: usize },
    Syntax { at: usize, expected: String },
    Store(Error),
}

impl From<LexError> for ParseError {
    fn from(e: LexError) -> Self {
        ParseError::Lexical { text: e.text, at: e.at }
    }
}

impl From<Error> for ParseError {
    fn from(e: Error) -> Self {
        ParseError::Store(e)
    }
}

type R<T> = Result<T, ParseError>;

/// The untyped proof-term tree of the first pass.
#[derive(Clone)]
enum U {
    /// with the byte range of its text and its destructor tail (`tail_of`)
    Lambda(Name, Annot, Box<U>, (usize, usize), Option<usize>),
    Mu(Name, PropId, Box<UCmd>),
    MuTilde(Name, PropId, Box<UCmd>),
    Goal(String),
    Deleg(String),
    Laog(String),
    Geled(String),
    TrueIntro,
    FalseElim,
    Leaf(Name),
    /// a first-order term: an application, or a referent
    Fo(TermId),
    Group(Box<U>),
    Pair(TermId, Box<U>),
    /// with its destructor tail (`tail_of`)
    Destruct(Name, SortId, Box<U>, Option<usize>),
    Chain(Box<U>, Box<U>),
}

#[derive(Clone)]
struct UCmd {
    term: U,
    formula: Option<PropId>,
    ctx: U,
}

pub struct Parser<'s> {
    toks: Vec<Token>,
    pos: usize,
    end: usize,
    mode: Mode,
    st: &'s mut Store,
    src: String,
    depth: usize,
    max_depth: usize,
    /// the deepest level `nested` reached (for the left chains built in loops)
    peak: usize,
}

/// The deepest nesting the parser reads (parentheses, binders, operands of
/// right-associative operators, `*`): deeper text is refused, not a stack
/// overflow.  A caller needs a stack of about 2 KiB per level (the CLI runs
/// the parser on a thread with 1 GiB).
pub const MAX_DEPTH: usize = 100_000;

impl<'s> Parser<'s> {
    pub fn new(st: &'s mut Store, text: &str, mode: Mode) -> R<Self> {
        let toks = lex(text, mode)?;
        Ok(Parser { toks, pos: 0, end: text.len(), mode, st, src: text.to_owned(), depth: 0, max_depth: MAX_DEPTH, peak: 0 })
    }

    /// A parser that refuses text nested deeper than `max_depth`.
    pub fn with_max_depth(mut self, max_depth: usize) -> Self {
        self.max_depth = max_depth;
        self
    }

    fn nested<T>(&mut self, f: impl FnOnce(&mut Self) -> R<T>) -> R<T> {
        if self.depth >= self.max_depth {
            return self.fail("text nested less deeply");
        }
        self.depth += 1;
        self.peak = self.peak.max(self.depth);
        let r = f(self);
        self.depth -= 1;
        r
    }

    /// A left-nested chain built in a loop (`A - B - C`, `A /\ B /\ C`, `P a b c`, `f a b`) is
    /// one level deeper per element, which the recursion of `nested` does not count (G4 review
    /// 2.4).  Start one: returns the enclosing peak, to be handed to `chain_end`.
    fn chain_start(&mut self) -> usize {
        std::mem::replace(&mut self.peak, self.depth)
    }

    /// The chain has `n` links: refused when they and its deepest element pass the limit, so
    /// that no term the parser builds is deeper than `max_depth`.
    fn chain_step(&self, n: usize) -> R<()> {
        if self.peak.saturating_add(n) > self.max_depth {
            return self.fail("text nested less deeply");
        }
        Ok(())
    }

    fn chain_end(&mut self, outer: usize, n: usize) {
        self.peak = outer.max(self.peak.saturating_add(n));
    }

    // -- tokens ----------------------------------------------------------------

    fn peek(&self) -> Option<&Tok> {
        self.toks.get(self.pos).map(|t| &t.tok)
    }

    fn peek_at(&self, k: usize) -> Option<&Tok> {
        self.toks.get(self.pos + k).map(|t| &t.tok)
    }

    fn at(&self) -> usize {
        self.toks.get(self.pos).map_or(self.end, |t| t.at)
    }

    fn fail<T>(&self, expected: &str) -> R<T> {
        Err(ParseError::Syntax { at: self.at(), expected: expected.to_owned() })
    }

    fn eat(&mut self, tok: &Tok) -> bool {
        if self.peek() == Some(tok) {
            self.pos += 1;
            true
        } else {
            false
        }
    }

    fn expect(&mut self, tok: &Tok, what: &str) -> R<()> {
        if self.eat(tok) {
            Ok(())
        } else {
            self.fail(what)
        }
    }

    /// A name that is not a reserved word of the current language.
    fn ident(&mut self) -> R<Name> {
        match self.peek().cloned() {
            Some(Tok::Name(w)) if !(self.mode == Mode::Command && COMMAND_KEYWORDS.contains(&w.as_str())) => {
                self.pos += 1;
                Ok(self.st.name(&w)?)
            }
            _ => self.fail("a name"),
        }
    }

    fn is_ident(&self) -> bool {
        matches!(self.peek(), Some(Tok::Name(w))
            if !(self.mode == Mode::Command && COMMAND_KEYWORDS.contains(&w.as_str())))
    }

    // -- for the command parser (commands.rs) --
    pub(crate) fn peek_tok(&self) -> Option<&Tok> {
        self.peek()
    }

    pub(crate) fn peek_tok_at(&self, k: usize) -> Option<&Tok> {
        self.peek_at(k)
    }

    pub(crate) fn advance(&mut self) {
        self.pos += 1;
    }

    pub(crate) fn eat_tok(&mut self, tok: &Tok) -> bool {
        self.eat(tok)
    }

    pub(crate) fn expect_tok(&mut self, tok: &Tok, what: &str) -> R<()> {
        self.expect(tok, what)
    }

    pub(crate) fn name_arg(&mut self) -> R<Name> {
        self.ident()
    }

    pub(crate) fn at_ident(&self) -> bool {
        self.is_ident()
    }

    pub(crate) fn syntax_error<T>(&self, what: &str) -> R<T> {
        self.fail(what)
    }

    pub(crate) fn store(&mut self) -> &mut Store {
        self.st
    }

    pub fn finish(&self) -> R<()> {
        if self.pos == self.toks.len() {
            Ok(())
        } else {
            self.fail("the end of the text")
        }
    }

    // -- sorts -------------------------------------------------------------------

    pub fn sort(&mut self) -> R<SortId> {
        self.nested(Self::sort_inner)
    }

    fn sort_inner(&mut self) -> R<SortId> {
        let left = self.sort_atom()?;
        if self.eat(&Tok::Arrow) {
            let right = self.sort()?;
            Ok(self.st.sort(Sort::Arr(left, right))?)
        } else {
            Ok(left)
        }
    }

    fn sort_atom(&mut self) -> R<SortId> {
        if self.eat(&Tok::Type) {
            return Ok(self.st.sort(Sort::Set)?);
        }
        if self.eat(&Tok::Bool) {
            return Ok(self.st.sort(Sort::Prop)?);
        }
        if self.eat(&Tok::LBrack) {
            let s = self.sort()?;
            self.expect(&Tok::RBrack, "]")?;
            return Ok(s);
        }
        if self.mode == Mode::Printed && self.eat(&Tok::LParen) {
            let s = self.sort()?;
            self.expect(&Tok::RParen, ")")?;
            return Ok(s);
        }
        let n = self.ident()?;
        Ok(self.st.sort(Sort::Sym(n))?)
    }

    // -- first-order terms ---------------------------------------------------------

    fn starts_fo_atom(&self) -> bool {
        match self.peek() {
            Some(Tok::Referent(_)) | Some(Tok::LParen) => true,
            Some(Tok::LBrack) => self.mode == Mode::Printed,
            Some(Tok::Name(_)) => self.is_ident(),
            _ => false,
        }
    }

    fn fo_atom(&mut self) -> R<TermId> {
        self.nested(Self::fo_atom_inner)
    }

    fn fo_atom_inner(&mut self) -> R<TermId> {
        match self.peek().cloned() {
            Some(Tok::Referent(r)) => {
                self.pos += 1;
                Ok(self.st.sym_term(&r)?)
            }
            Some(Tok::LParen) => {
                self.pos += 1;
                let t = self.foterm()?;
                self.expect(&Tok::RParen, ")")?;
                Ok(t)
            }
            Some(Tok::LBrack) if self.mode == Mode::Printed => {
                self.pos += 1;
                let t = self.foterm()?;
                self.expect(&Tok::RBrack, "]")?;
                Ok(t)
            }
            _ => {
                let n = self.ident()?;
                Ok(self.st.term(FoTerm::Sym(n))?)
            }
        }
    }

    pub fn foterm(&mut self) -> R<TermId> {
        let outer = self.chain_start();
        let mut t = self.fo_atom()?;
        let mut n = 0;
        while self.starts_fo_atom() {
            n += 1;
            self.chain_step(n)?;
            let a = self.fo_atom()?;
            t = self.st.term(FoTerm::App(t, a))?;
        }
        self.chain_step(n)?;
        self.chain_end(outer, n);
        Ok(t)
    }

    // -- propositions ----------------------------------------------------------------

    pub fn prop(&mut self) -> R<PropId> {
        let outer = self.chain_start();
        let mut left = self.imp()?;
        let mut n = 0;
        while self.eat(&Tok::Minus) {
            n += 1;
            self.chain_step(n)?;
            let right = self.imp()?;
            left = self.st.prop(Prop::Bin(BinOp::Minus, left, right))?;
        }
        self.chain_step(n)?;
        self.chain_end(outer, n);
        Ok(left)
    }

    fn imp(&mut self) -> R<PropId> {
        self.nested(Self::imp_inner)
    }

    fn imp_inner(&mut self) -> R<PropId> {
        let left = self.or()?;
        if self.eat(&Tok::Arrow) {
            let right = self.imp()?;
            Ok(self.st.prop(Prop::Bin(BinOp::Imp, left, right))?)
        } else {
            Ok(left)
        }
    }

    fn or(&mut self) -> R<PropId> {
        let outer = self.chain_start();
        let mut left = self.and()?;
        let mut n = 0;
        while self.eat(&Tok::Or) {
            n += 1;
            self.chain_step(n)?;
            let right = self.and()?;
            left = self.st.prop(Prop::Bin(BinOp::Or, left, right))?;
        }
        self.chain_step(n)?;
        self.chain_end(outer, n);
        Ok(left)
    }

    fn and(&mut self) -> R<PropId> {
        let outer = self.chain_start();
        let mut left = self.unary()?;
        let mut n = 0;
        while self.eat(&Tok::And) {
            n += 1;
            self.chain_step(n)?;
            let right = self.unary()?;
            left = self.st.prop(Prop::Bin(BinOp::And, left, right))?;
        }
        self.chain_step(n)?;
        self.chain_end(outer, n);
        Ok(left)
    }

    fn unary(&mut self) -> R<PropId> {
        self.nested(Self::unary_inner)
    }

    fn unary_inner(&mut self) -> R<PropId> {
        match self.peek() {
            Some(Tok::Neg) => {
                self.pos += 1;
                let p = self.unary()?;
                Ok(self.st.prop(Prop::Neg(p))?)
            }
            Some(Tok::Minus) if self.mode == Mode::Printed => {
                self.pos += 1;
                let p = self.unary()?;
                let t = self.st.truth()?;
                Ok(self.st.prop(Prop::Bin(BinOp::Minus, t, p))?)
            }
            Some(Tok::Forall) | Some(Tok::Exists) => self.quant(),
            _ => self.app(),
        }
    }

    fn quant(&mut self) -> R<PropId> {
        let q = if self.eat(&Tok::Forall) {
            Quantifier::Forall
        } else {
            self.expect(&Tok::Exists, "a quantifier")?;
            Quantifier::Exists
        };
        let mut names = vec![self.ident()?];
        while self.eat(&Tok::Comma) {
            names.push(self.ident()?);
        }
        self.expect(&Tok::Colon, ":")?;
        let s = self.sort()?;
        self.expect(&Tok::Comma, ",")?;
        let body = self.prop()?;
        Ok(self.st.prop(Prop::Quant(q, names, s, body))?)
    }

    fn app(&mut self) -> R<PropId> {
        let outer = self.chain_start();
        let mut p = self.prop_atom()?;
        let mut n = 0;
        loop {
            n += 1;
            if self.mode == Mode::Command {
                if !self.eat(&Tok::LBrack) {
                    break;
                }
                self.chain_step(n)?;
                let t = self.foterm()?;
                self.expect(&Tok::RBrack, "]")?;
                p = self.st.prop(Prop::App(p, t))?;
            } else {
                if !self.starts_fo_atom() {
                    break;
                }
                self.chain_step(n)?;
                let t = self.fo_atom()?;
                p = self.st.prop(Prop::App(p, t))?;
            }
        }
        self.chain_step(n - 1)?;
        self.chain_end(outer, n - 1);
        Ok(p)
    }

    fn prop_atom(&mut self) -> R<PropId> {
        self.nested(Self::prop_atom_inner)
    }

    fn prop_atom_inner(&mut self) -> R<PropId> {
        if self.eat(&Tok::True) {
            return Ok(self.st.truth()?);
        }
        if self.eat(&Tok::False) {
            return Ok(self.st.falsity()?);
        }
        if self.eat(&Tok::LParen) {
            let p = self.prop()?;
            self.expect(&Tok::RParen, ")")?;
            return Ok(p);
        }
        let n = self.ident()?;
        Ok(self.st.prop(Prop::Sym(n))?)
    }

    // -- proof terms: the untyped pass --------------------------------------------------

    fn chain(&mut self) -> R<U> {
        self.nested(Self::chain_inner)
    }

    fn chain_inner(&mut self) -> R<U> {
        let left = self.tight()?;
        if self.eat(&Tok::Star) {
            let right = self.chain()?;
            Ok(U::Chain(Box::new(left), Box::new(right)))
        } else {
            Ok(left)
        }
    }

    fn annot(&mut self) -> R<Annot> {
        let (save, peak) = (self.pos, self.peak);
        if let Ok(p) = self.prop() {
            if self.peek() == Some(&Tok::Dot) {
                return Ok(Annot::Prop(p));
            }
        }
        (self.pos, self.peak) = (save, peak);
        Ok(Annot::Sort(self.sort()?))
    }

    fn site(&mut self) -> R<String> {
        match self.peek().cloned() {
            Some(Tok::Number(n)) => {
                self.pos += 1;
                Ok(n)
            }
            _ => self.fail("a site number"),
        }
    }

    fn command(&mut self) -> R<UCmd> {
        self.expect(&Tok::Lt, "<")?;
        let term = self.chain()?;
        let formula = if self.eat(&Tok::Parallel) {
            None
        } else {
            self.expect(&Tok::Colon, ": or ||")?;
            if self.eat(&Tok::Colon) {
                None
            } else {
                let p = self.prop()?;
                self.expect(&Tok::Colon, ":")?;
                Some(p)
            }
        };
        let ctx = self.chain()?;
        self.expect(&Tok::Gt, ">")?;
        Ok(UCmd { term, formula, ctx })
    }

    fn tight(&mut self) -> R<U> {
        self.nested(Self::tight_inner)
    }

    fn tight_inner(&mut self) -> R<U> {
        match self.peek().cloned() {
            Some(Tok::Lambda) => {
                let start = self.at();
                self.pos += 1;
                let x = self.ident()?;
                self.expect(&Tok::Colon, ":")?;
                let a = self.annot()?;
                self.expect(&Tok::Dot, ".")?;
                let body = self.tight()?;
                Ok(lambda(x, a, body, (start, self.at())))
            }
            Some(tok @ (Tok::Mu | Tok::MuTilde)) => {
                self.pos += 1;
                let x = self.ident()?;
                self.expect(&Tok::Colon, ":")?;
                let a = self.prop()?;
                self.expect(&Tok::Dot, ".")?;
                let c = Box::new(self.command()?);
                Ok(if tok == Tok::Mu { U::Mu(x, a, c) } else { U::MuTilde(x, a, c) })
            }
            Some(Tok::Question) => {
                self.pos += 1;
                Ok(U::Goal(self.site()?))
            }
            Some(Tok::Bang) => {
                self.pos += 1;
                Ok(U::Deleg(self.site()?))
            }
            Some(Tok::Number(n)) => {
                self.pos += 1;
                if self.eat(&Tok::Question) {
                    Ok(U::Laog(n))
                } else if self.eat(&Tok::Bang) {
                    Ok(U::Geled(n))
                } else {
                    self.fail("? or ! after a site number")
                }
            }
            Some(Tok::TrueIntro) => {
                self.pos += 1;
                Ok(U::TrueIntro)
            }
            Some(Tok::FalseElim) => {
                self.pos += 1;
                Ok(U::FalseElim)
            }
            Some(Tok::Referent(_)) => Ok(U::Fo(self.foterm()?)),
            Some(Tok::Name(label))
                if crate::syntax::site_label(&label) && matches!(self.peek_at(1), Some(Tok::Question | Tok::Bang)) =>
            {
                self.pos += 1;
                if self.eat(&Tok::Question) {
                    Ok(U::Laog(label))
                } else {
                    self.expect(&Tok::Bang, "!")?;
                    Ok(U::Geled(label))
                }
            }
            Some(Tok::Name(_)) => {
                let (save, peak) = (self.pos, self.peak);
                let n = self.ident()?;
                if self.starts_fo_atom() {
                    (self.pos, self.peak) = (save, peak);
                    Ok(U::Fo(self.foterm()?))
                } else {
                    Ok(U::Leaf(n))
                }
            }
            Some(Tok::LParen) => self.parenthesised(),
            _ => self.fail("a proof term"),
        }
    }

    fn parenthesised(&mut self) -> R<U> {
        self.expect(&Tok::LParen, "(")?;
        // (x:S).e
        if matches!(self.peek(), Some(Tok::Name(_))) && self.peek_at(1) == Some(&Tok::Colon) {
            let x = self.ident()?;
            self.expect(&Tok::Colon, ":")?;
            let s = self.sort()?;
            self.expect(&Tok::RParen, ")")?;
            self.expect(&Tok::Dot, ".")?;
            let body = self.chain()?;
            return Ok(destruct(x, s, body));
        }
        // (u,t)
        let (save, peak) = (self.pos, self.peak);
        if self.starts_fo_atom() {
            if let Ok(u) = self.foterm() {
                if self.eat(&Tok::Comma) {
                    let t = self.chain()?;
                    self.expect(&Tok::RParen, ")")?;
                    return Ok(U::Pair(u, Box::new(t)));
                }
            }
        }
        (self.pos, self.peak) = (save, peak);
        let inner = self.chain()?;
        self.expect(&Tok::RParen, ")")?;
        Ok(U::Group(Box::new(inner)))
    }

    // -- proof terms: the slots ------------------------------------------------------

    fn classify_term(&mut self, u: U) -> R<Term> {
        if let U::Lambda(.., Some(n)) = &u {
            let n = *n;
            return self.classify_destruct_tail(u, n);
        }
        Ok(match u {
            U::Chain(l, r) => Term::Sonc(Box::new(self.classify_ctx(*l)?), Box::new(self.classify_term(*r)?)),
            U::Lambda(x, a, b, _, _) => Term::Lambda(x, a, Box::new(self.classify_term(*b)?)),
            U::Mu(x, a, c) => Term::Mu(x, a, Box::new(self.classify_cmd(*c)?)),
            U::Goal(n) => Term::Goal(n),
            U::Deleg(n) => Term::Deleg(n),
            U::TrueIntro => Term::TrueIntro,
            U::Leaf(n) => Term::Leaf(n),
            U::Pair(fo, t) => Term::Pair(fo, Box::new(self.classify_term(*t)?)),
            U::Group(inner) => self.classify_term(*inner)?,
            U::Fo(t) => {
                if let Some(site) = crate::syntax::labelled_site(self.st, t)? {
                    return Ok(site);
                }
                if self.is_injection(t)? {
                    return Err(Error::OutsideFragment.into());
                }
                return self.fail("a proof, found a first-order term");
            }
            U::MuTilde(..) | U::Laog(_) | U::Geled(_) | U::FalseElim | U::Destruct(..) => {
                return self.fail("a proof, found a refutation or a first-order term");
            }
        })
    }

    // In a proof slot L(t) and R(t) are disjunction injections. In a first-order
    // slot those same letters remain ordinary function names.
    fn is_injection(&self, t: TermId) -> R<bool> {
        let FoTerm::App(head, _) = self.st.term_node(t)? else { return Ok(false) };
        let FoTerm::Sym(n) = self.st.term_node(*head)? else { return Ok(false) };
        Ok(matches!(self.st.text(*n)?, "L" | "R"))
    }

    /// A co-abstraction whose body ends in a destructor, read in a proof
    /// slot: Fellowship prints `(\y:A.(x:S).e)*t` without the parentheses
    /// (SPEC C.3), and the destructor's body, read as far as possible,
    /// took the `*t`.  It is given back (SPEC C.4): of the readings with a
    /// refutation on the left and a proof on the right, the one Fellowship
    /// prints as the text read, else the longest destructor body.
    fn classify_destruct_tail(&mut self, u: U, n: usize) -> R<Term> {
        let text = match &u {
            U::Lambda(_, _, _, (start, end), _) => self.src.get(*start..*end).unwrap_or("").trim_end().to_owned(),
            _ => String::new(),
        };
        let mut first = None;
        for k in (1..n).rev() {
            let Some((left, rest)) = split_destruct_tail(u.clone(), k) else {
                break;
            };
            let (save, peak) = (self.pos, self.peak);
            let reading =
                self.classify_ctx(left).and_then(|c| Ok(Term::Sonc(Box::new(c), Box::new(self.classify_term(rest)?))));
            (self.pos, self.peak) = (save, peak);
            if let Ok(t) = reading {
                for mode in [print::Commands::Fellowship, print::Commands::Traced] {
                    let mut printed = String::new();
                    print::term_into(self.st, &t, mode, &mut printed)?;
                    if printed == text {
                        return Ok(t);
                    }
                }
                first.get_or_insert(t);
            }
        }
        match first {
            Some(t) => Ok(t),
            None => self.fail("a proof, found a refutation"),
        }
    }

    fn classify_ctx(&mut self, u: U) -> R<Ctx> {
        Ok(match u {
            U::Chain(l, r) => {
                let rest = Box::new(self.classify_ctx(*r)?);
                match *l {
                    U::Fo(t) => Ctx::ConsFo(t, rest),
                    U::Group(inner) if matches!(*inner, U::Fo(_)) => match *inner {
                        U::Fo(t) => Ctx::ConsFo(t, rest),
                        _ => return self.fail("a first-order term"),
                    },
                    other => Ctx::Cons(Box::new(self.classify_term(other)?), rest),
                }
            }
            U::Lambda(x, a, b, _, _) => match a {
                Annot::Prop(p) => Ctx::CoLambda(x, p, Box::new(self.classify_ctx(*b)?)),
                Annot::Sort(_) => return self.fail("a proposition annotating a co-abstraction"),
            },
            U::MuTilde(x, a, c) => Ctx::MuTilde(x, a, Box::new(self.classify_cmd(*c)?)),
            U::Laog(n) => Ctx::Laog(n),
            U::Geled(n) => Ctx::Geled(n),
            U::FalseElim => Ctx::FalseElim,
            U::Leaf(n) => Ctx::Leaf(n),
            U::Destruct(x, s, b, _) => Ctx::Destruct(x, s, Box::new(self.classify_ctx(*b)?)),
            U::Group(inner) => self.classify_ctx(*inner)?,
            U::Mu(..) | U::Goal(_) | U::Deleg(_) | U::TrueIntro | U::Fo(_) | U::Pair(..) => {
                return self.fail("a refutation, found a proof or a first-order term");
            }
        })
    }

    fn classify_cmd(&mut self, c: UCmd) -> R<Command> {
        Ok(Command { term: self.classify_term(c.term)?, formula: c.formula, ctx: self.classify_ctx(c.ctx)? })
    }

    /// A proof term; `None` reads the category from the leading binder, as
    /// Fellowship prints them (a refutation begins with `μ'`).
    pub fn proof_term(&mut self, category: Option<bool>) -> R<ProofTerm> {
        let is_ctx = category.unwrap_or_else(|| self.peek() == Some(&Tok::MuTilde));
        let u = self.chain()?;
        if is_ctx {
            Ok(ProofTerm::Ctx(self.classify_ctx(u)?))
        } else {
            Ok(ProofTerm::Term(self.classify_term(u)?))
        }
    }
}

/// The chain of a destructor's body at the end of a co-abstraction (through
/// co-abstractions and destructors nested in it): its number of
/// `*`-separated parts, when more than one.  Computed once per node from its
/// child when the node is built (`lambda`, `destruct`), so reading it at
/// every `λ` of a chain costs nothing (G2 review, condition 3).
fn tail_of(u: &U) -> Option<usize> {
    match u {
        U::Lambda(.., tail) | U::Destruct(.., tail) => *tail,
        _ => None,
    }
}

fn lambda(x: Name, a: Annot, body: U, span: (usize, usize)) -> U {
    let tail = match a {
        Annot::Prop(_) => tail_of(&body),
        Annot::Sort(_) => None,
    };
    U::Lambda(x, a, Box::new(body), span, tail)
}

fn destruct(x: Name, s: SortId, body: U) -> U {
    let tail = match &body {
        U::Chain(..) => {
            let mut n = 1;
            let mut cur: &U = &body;
            while let U::Chain(_, r) = cur {
                n += 1;
                cur = r;
            }
            Some(n)
        }
        other => tail_of(other),
    };
    U::Destruct(x, s, Box::new(body), tail)
}

/// `\y:A.(x:S).l1*...*ln` split after `lk`: the co-abstraction with the
/// body `l1*...*lk`, and `l(k+1)*...*ln`.
fn split_destruct_tail(u: U, k: usize) -> Option<(U, U)> {
    match u {
        U::Lambda(x, a, b, span, _) => {
            let (inner, rest) = split_destruct_tail(*b, k)?;
            Some((lambda(x, a, inner, span), rest))
        }
        U::Destruct(x, s, body, _) if !matches!(*body, U::Chain(..)) => {
            let (inner, rest) = split_destruct_tail(*body, k)?;
            Some((destruct(x, s, inner), rest))
        }
        U::Destruct(x, s, body, _) => {
            let mut parts = Vec::new();
            let mut cur = *body;
            loop {
                match cur {
                    U::Chain(l, r) => {
                        parts.push(*l);
                        cur = *r;
                    }
                    last => {
                        parts.push(last);
                        break;
                    }
                }
            }
            if k == 0 || k >= parts.len() {
                return None;
            }
            let tail = parts.split_off(k);
            let rebuild = |v: Vec<U>| v.into_iter().rev().reduce(|acc, l| U::Chain(Box::new(l), Box::new(acc)));
            Some((destruct(x, s, rebuild(parts)?), rebuild(tail)?))
        }
        _ => None,
    }
}

// -- whole texts ------------------------------------------------------------------------

pub fn parse_prop(st: &mut Store, text: &str, mode: Mode) -> R<PropId> {
    let mut p = Parser::new(st, text, mode)?;
    let r = p.prop()?;
    p.finish()?;
    Ok(r)
}

pub fn parse_sort(st: &mut Store, text: &str, mode: Mode) -> R<SortId> {
    let mut p = Parser::new(st, text, mode)?;
    let r = p.sort()?;
    p.finish()?;
    Ok(r)
}

pub fn parse_foterm(st: &mut Store, text: &str, mode: Mode) -> R<TermId> {
    let mut p = Parser::new(st, text, mode)?;
    let r = p.foterm()?;
    p.finish()?;
    Ok(r)
}

/// A printed proof term (SPEC C.4): `category` `Some(true)` for a
/// refutation, `Some(false)` for a proof, `None` from the leading binder.
pub fn parse_proof_term(st: &mut Store, text: &str, category: Option<bool>) -> R<ProofTerm> {
    let mut p = Parser::new(st, text, Mode::Printed)?;
    let r = p.proof_term(category)?;
    p.finish()?;
    Ok(r)
}
