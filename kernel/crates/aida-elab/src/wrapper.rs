//! The wrapper's grammar (`core/ac/syntax.py`), read by the kernel for the parser switch
//! (`ACDC_PARSER`, PLAN M5).  Lark stays the reference; this reader gives the same trees for
//! the same texts and refuses the texts Lark refuses.
//!
//! It is not the reader of Fellowship's language (`parser.rs`), and its trees are not the
//! kernel's: the wrapper's language keeps `-A` as co-negation (the kernel reads it as
//! `true - A`), allows an annotation on a leaf or a site (`x:A`, `?1:A`, `1:A?`), writes a
//! command only as `<t||e>`, has the unicode spellings, reads `_T_` and `_F_` as names, and has
//! no `/\`, `\/` and no quantifier as an operand.  So the tree here is the wrapper's own
//! (`W…`, the classes of `core/ac/prop.py` and `core/ac/ast.py`), with names as text; nothing
//! is interned and nothing here reaches the checker.
//!
//! Lexis as Lark's basic lexer: at each position the first terminal that matches, in the
//! order priority, then width (`||`; `μ'` `;:'`; `μ` `;:` `λ` `\`; `->`, the keywords; then
//! referents, names, numbers; then one-character signs).  Proof terms are read in two passes,
//! as the grammar's two categories would: an untyped tree, then the slot (proof or
//! refutation) decides each part.

use std::fmt::Write as _;

/// The deepest nesting read (parentheses, binders, operands, `*`); deeper text is refused.
pub const MAX_DEPTH: usize = 100_000;

#[derive(Clone, PartialEq, Eq, Debug)]
pub enum WSort {
    Set,
    Prop,
    Sym(String),
    Arr(Box<WSort>, Box<WSort>),
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub enum WTerm {
    Sym(String),
    App(Box<WTerm>, Box<WTerm>),
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum WOp {
    Imp,
    Minus,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub enum WProp {
    True,
    False,
    Sym(String),
    App(Box<WProp>, WTerm),
    Neg(Box<WProp>),
    CoNeg(Box<WProp>),
    Bin(WOp, Box<WProp>, Box<WProp>),
    /// `true` for `forall`
    Quant(bool, Vec<String>, WSort, Box<WProp>),
}

/// The classes of `core/ac/ast.py`; a site's number is its text (`1.2`) or its label.
#[derive(Clone, PartialEq, Eq, Debug)]
pub enum WProof {
    Lamda(String, WProp, Box<WProof>),
    Admal(String, WProp, Box<WProof>),
    Mu(String, WProp, Box<WProof>, Box<WProof>),
    Mutilde(String, WProp, Box<WProof>, Box<WProof>),
    Sonc(Box<WProof>, Box<WProof>),
    Cons(Box<WProof>, Box<WProof>),
    ConsFo(WTerm, Box<WProof>),
    Pair(WTerm, Box<WProof>),
    Destruct(String, WSort, Box<WProof>),
    Goal(String, Option<WProp>),
    Deleg(String, Option<WProp>),
    Laog(String, Option<WProp>),
    Geled(String, Option<WProp>),
    Di(String, Option<WProp>),
    Id(String, Option<WProp>),
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub enum Wrapper {
    Prop(WProp),
    Sort(WSort),
    Term(WTerm),
    Proof(WProof),
}

/// The site labels of a labelled term (`core/comp/labelled.py`).
pub const SITE_LABELS: [&str; 3] = ["IN", "OUT", "UNDEC"];

// -- lexis ----------------------------------------------------------------------------------

#[derive(Clone, PartialEq, Eq, Debug)]
enum T {
    Parallel,
    MuTilde,
    Mu,
    Lambda,
    Arrow,
    True,
    False,
    Forall,
    Exists,
    Set,
    Bool,
    Referent(String),
    Name(String),
    Number(String),
    Star,
    Minus,
    Neg,
    LParen,
    RParen,
    LBrack,
    RBrack,
    Comma,
    Colon,
    Dot,
    Lt,
    Gt,
    Question,
    Bang,
}

const KEYWORDS: [(&str, T); 6] = [
    ("true", T::True),
    ("false", T::False),
    ("forall", T::Forall),
    ("exists", T::Exists),
    ("type", T::Set),
    ("bool", T::Bool),
];

fn word_char(c: char) -> bool {
    c.is_ascii_alphanumeric() || c == '_'
}

fn lex(text: &str) -> Result<Vec<(T, usize)>, String> {
    let mut out = Vec::new();
    let mut i = 0;
    while let Some(rest) = text.get(i..) {
        let Some(c) = rest.chars().next() else { break };
        if matches!(c, ' ' | '\t' | '\n' | '\r' | '\u{c}') {
            i += 1;
            continue;
        }
        let word_end =
            |from: usize| rest.get(from..).map_or(from, |r| from + r.find(|c: char| !word_char(c)).unwrap_or(r.len()));
        // in Lark's order: priority, then width
        let fixed: [(&str, T); 12] = [
            ("||", T::Parallel),
            ("μ'", T::MuTilde),
            (";:'", T::MuTilde),
            ("μ", T::Mu),
            (";:", T::Mu),
            ("λ", T::Lambda),
            ("\\", T::Lambda),
            ("->", T::Arrow),
            ("⊤", T::True),
            ("⊥", T::False),
            ("∀", T::Forall),
            ("∃", T::Exists),
        ];
        if let Some((s, t)) = fixed.iter().find(|(s, _)| rest.starts_with(*s)) {
            out.push((t.clone(), i));
            i += s.len();
            continue;
        }
        // keywords (priority 3) need a right boundary
        if c.is_ascii_alphabetic() {
            let end = word_end(0);
            let word = rest.get(..end).unwrap_or("");
            if let Some((_, t)) = KEYWORDS.iter().find(|(k, _)| *k == word) {
                out.push((t.clone(), i));
                i += end;
                continue;
            }
        }
        // a referent: ?x or !x, never a site label
        if (c == '?' || c == '!') && rest.get(1..2).is_some_and(|d| d.chars().all(|d| d.is_ascii_alphabetic())) {
            let end = 1 + rest.get(1..).map_or(0, |r| r.find(|c: char| !word_char(c)).unwrap_or(r.len()));
            let word = rest.get(1..end).unwrap_or("");
            if !SITE_LABELS.contains(&word) {
                out.push((T::Referent(rest.get(..end).unwrap_or("").to_owned()), i));
                i += end;
                continue;
            }
        }
        if c.is_ascii_alphabetic() || c == '_' {
            let end = word_end(0);
            out.push((T::Name(rest.get(..end).unwrap_or("").to_owned()), i));
            i += end;
            continue;
        }
        if c.is_ascii_digit() {
            let end = rest.find(|c: char| !c.is_ascii_digit()).unwrap_or(rest.len());
            out.push((T::Number(rest.get(..end).unwrap_or("").to_owned()), i));
            i += end;
            continue;
        }
        let t = match c {
            '*' => T::Star,
            '-' => T::Minus,
            '~' | '¬' => T::Neg,
            '(' => T::LParen,
            ')' => T::RParen,
            '[' => T::LBrack,
            ']' => T::RBrack,
            ',' => T::Comma,
            ':' => T::Colon,
            '.' => T::Dot,
            '<' => T::Lt,
            '>' => T::Gt,
            '?' => T::Question,
            '!' => T::Bang,
            _ => return Err(format!("no terminal matches {:?} at {i}", rest.chars().take(10).collect::<String>())),
        };
        out.push((t, i));
        i += c.len_utf8();
    }
    Ok(out)
}

// -- the untyped proof-term tree ----------------------------------------------------------

#[derive(Clone)]
enum U {
    Lam(String, WProp, Box<U>),
    Mu(String, WProp, Box<U>, Box<U>),
    MuTilde(String, WProp, Box<U>, Box<U>),
    Goal(String, Option<WProp>),
    Deleg(String, Option<WProp>),
    Laog(String, Option<WProp>),
    Geled(String, Option<WProp>),
    Name(String, Option<WProp>),
    /// a first-order term of at least two atoms, or one beginning with a referent
    Fo(WTerm),
    Group(Box<U>),
    Pair(WTerm, Box<U>),
    Destruct(String, WSort, Box<U>),
    Chain(Box<U>, Box<U>),
}

type R<T> = Result<T, String>;

struct P {
    toks: Vec<(T, usize)>,
    pos: usize,
    len: usize,
    depth: usize,
    /// the deepest level `nested` reached (for the left chains built in loops)
    peak: usize,
}

impl P {
    fn peek(&self) -> Option<&T> {
        self.toks.get(self.pos).map(|(t, _)| t)
    }

    fn peek_at(&self, k: usize) -> Option<&T> {
        self.toks.get(self.pos + k).map(|(t, _)| t)
    }

    fn at(&self) -> usize {
        self.toks.get(self.pos).map_or(self.len, |(_, a)| *a)
    }

    fn fail<X>(&self, what: &str) -> R<X> {
        Err(format!("expected {what} at {}", self.at()))
    }

    fn eat(&mut self, t: &T) -> bool {
        if self.peek() == Some(t) {
            self.pos += 1;
            true
        } else {
            false
        }
    }

    fn expect(&mut self, t: &T, what: &str) -> R<()> {
        if self.eat(t) {
            Ok(())
        } else {
            self.fail(what)
        }
    }

    fn nested<X>(&mut self, f: impl FnOnce(&mut Self) -> R<X>) -> R<X> {
        if self.depth >= MAX_DEPTH {
            return self.fail("text nested less deeply");
        }
        self.depth += 1;
        self.peak = self.peak.max(self.depth);
        let r = f(self);
        self.depth -= 1;
        r
    }

    /// A left-nested chain built in a loop (`A - B - C`, `P a b c`, `f a b`) is one level deeper
    /// per element, which the recursion of `nested` does not count (G4 review 2.4).  Start one:
    /// returns the enclosing peak, to be handed to `chain_end`.
    fn chain_start(&mut self) -> usize {
        std::mem::replace(&mut self.peak, self.depth)
    }

    /// The chain has `n` links: refused when they and its deepest element pass the limit, so
    /// that no tree is deeper than `MAX_DEPTH`.
    fn chain_step(&self, n: usize) -> R<()> {
        if self.peak.saturating_add(n) > MAX_DEPTH {
            return self.fail("text nested less deeply");
        }
        Ok(())
    }

    fn chain_end(&mut self, outer: usize, n: usize) {
        self.peak = outer.max(self.peak.saturating_add(n));
    }

    fn name(&mut self) -> R<String> {
        match self.peek().cloned() {
            Some(T::Name(n)) => {
                self.pos += 1;
                Ok(n)
            }
            _ => self.fail("a name"),
        }
    }

    // -- sorts ----------------------------------------------------------------------------

    fn sort(&mut self) -> R<WSort> {
        self.nested(|p| {
            let left = p.sort_atom()?;
            if p.eat(&T::Arrow) {
                Ok(WSort::Arr(Box::new(left), Box::new(p.sort()?)))
            } else {
                Ok(left)
            }
        })
    }

    fn sort_atom(&mut self) -> R<WSort> {
        match self.peek().cloned() {
            Some(T::Set) => {
                self.pos += 1;
                Ok(WSort::Set)
            }
            Some(T::Bool) => {
                self.pos += 1;
                Ok(WSort::Prop)
            }
            Some(T::Name(n)) => {
                self.pos += 1;
                Ok(WSort::Sym(n))
            }
            Some(open @ (T::LParen | T::LBrack)) => {
                self.pos += 1;
                let s = self.sort()?;
                self.expect(if open == T::LParen { &T::RParen } else { &T::RBrack }, "a closing bracket")?;
                Ok(s)
            }
            _ => self.fail("a sort"),
        }
    }

    // -- first-order terms ----------------------------------------------------------------

    fn starts_fatom(&self) -> bool {
        matches!(self.peek(), Some(T::Name(_) | T::Referent(_) | T::LParen | T::LBrack))
    }

    fn fatom(&mut self) -> R<WTerm> {
        self.nested(|p| match p.peek().cloned() {
            Some(T::Name(n)) | Some(T::Referent(n)) => {
                p.pos += 1;
                Ok(WTerm::Sym(n))
            }
            Some(open @ (T::LParen | T::LBrack)) => {
                p.pos += 1;
                let t = p.foterm()?;
                p.expect(if open == T::LParen { &T::RParen } else { &T::RBrack }, "a closing bracket")?;
                Ok(t)
            }
            _ => p.fail("a first-order term"),
        })
    }

    fn foterm(&mut self) -> R<WTerm> {
        Ok(self.foterm_counted()?.0)
    }

    /// A first-order term and its number of atoms.
    fn foterm_counted(&mut self) -> R<(WTerm, usize)> {
        let outer = self.chain_start();
        let mut t = self.fatom()?;
        let mut n = 1;
        while self.starts_fatom() {
            self.chain_step(n)?;
            let a = self.fatom()?;
            t = WTerm::App(Box::new(t), Box::new(a));
            n += 1;
        }
        self.chain_step(n - 1)?;
        self.chain_end(outer, n - 1);
        Ok((t, n))
    }

    // -- propositions: prop, quant, minus, imp, neg, papp, patom --------------------------

    fn prop(&mut self) -> R<WProp> {
        self.nested(|p| {
            if matches!(p.peek(), Some(T::Forall | T::Exists)) {
                return p.quant();
            }
            let outer = p.chain_start();
            let mut left = p.imp()?;
            let mut n = 0;
            while p.eat(&T::Minus) {
                n += 1;
                p.chain_step(n)?;
                let right = p.imp()?;
                left = WProp::Bin(WOp::Minus, Box::new(left), Box::new(right));
            }
            p.chain_step(n)?;
            p.chain_end(outer, n);
            Ok(left)
        })
    }

    fn quant(&mut self) -> R<WProp> {
        let forall = self.eat(&T::Forall);
        if !forall {
            self.expect(&T::Exists, "a quantifier")?;
        }
        let mut names = vec![self.name()?];
        while self.eat(&T::Comma) {
            names.push(self.name()?);
        }
        self.expect(&T::Colon, ":")?;
        let s = self.sort()?;
        self.expect(&T::Comma, ",")?;
        let body = self.prop()?;
        Ok(WProp::Quant(forall, names, s, Box::new(body)))
    }

    fn imp(&mut self) -> R<WProp> {
        self.nested(|p| {
            let left = p.neg()?;
            if p.eat(&T::Arrow) {
                Ok(WProp::Bin(WOp::Imp, Box::new(left), Box::new(p.imp()?)))
            } else {
                Ok(left)
            }
        })
    }

    fn neg(&mut self) -> R<WProp> {
        self.nested(|p| {
            if p.eat(&T::Neg) {
                return Ok(WProp::Neg(Box::new(p.neg()?)));
            }
            if p.eat(&T::Minus) {
                return Ok(WProp::CoNeg(Box::new(p.neg()?)));
            }
            let outer = p.chain_start();
            let mut pred = p.patom()?;
            let mut n = 0;
            while p.starts_fatom() {
                n += 1;
                p.chain_step(n)?;
                let a = p.fatom()?;
                pred = WProp::App(Box::new(pred), a);
            }
            p.chain_step(n)?;
            p.chain_end(outer, n);
            Ok(pred)
        })
    }

    fn patom(&mut self) -> R<WProp> {
        match self.peek().cloned() {
            Some(T::True) => {
                self.pos += 1;
                Ok(WProp::True)
            }
            Some(T::False) => {
                self.pos += 1;
                Ok(WProp::False)
            }
            Some(T::Name(n)) => {
                self.pos += 1;
                Ok(WProp::Sym(n))
            }
            Some(T::LParen) => {
                self.pos += 1;
                let p = self.prop()?;
                self.expect(&T::RParen, ")")?;
                Ok(p)
            }
            _ => self.fail("a proposition"),
        }
    }

    // -- proof terms: the untyped pass ----------------------------------------------------

    fn annot(&mut self) -> R<Option<WProp>> {
        if self.eat(&T::Colon) {
            Ok(Some(self.prop()?))
        } else {
            Ok(None)
        }
    }

    fn number(&mut self) -> R<String> {
        let mut text = String::new();
        match self.peek().cloned() {
            Some(T::Number(n)) => {
                self.pos += 1;
                text.push_str(&n);
            }
            _ => return self.fail("a site number"),
        }
        while self.peek() == Some(&T::Dot) && matches!(self.peek_at(1), Some(T::Number(_))) {
            self.pos += 1;
            if let Some(T::Number(n)) = self.peek().cloned() {
                self.pos += 1;
                let _ = write!(text, ".{n}");
            }
        }
        Ok(text)
    }

    /// `?` or `!` after a site; a site named by a word must be a label
    fn after_site(&mut self, site: String, annot: Option<WProp>, label: bool) -> R<U> {
        if label && !SITE_LABELS.contains(&site.as_str()) {
            return Err(format!(
                "a site is named by a number, or in a labelled term by its label (IN, OUT, UNDEC); not '{site}'"
            ));
        }
        if self.eat(&T::Question) {
            Ok(U::Laog(site, annot))
        } else {
            self.expect(&T::Bang, "? or !")?;
            Ok(U::Geled(site, annot))
        }
    }

    fn site_after_mark(&mut self) -> R<String> {
        match self.peek().cloned() {
            Some(T::Number(_)) => self.number(),
            Some(T::Name(n)) => {
                self.pos += 1;
                if !SITE_LABELS.contains(&n.as_str()) {
                    return Err(format!(
                        "a site is named by a number, or in a labelled term by its label (IN, OUT, UNDEC); not '{n}'"
                    ));
                }
                Ok(n)
            }
            _ => self.fail("a site"),
        }
    }

    fn chain(&mut self) -> R<U> {
        self.nested(|p| {
            let left = p.tight()?;
            if p.eat(&T::Star) {
                Ok(U::Chain(Box::new(left), Box::new(p.chain()?)))
            } else {
                Ok(left)
            }
        })
    }

    fn command(&mut self) -> R<(U, U)> {
        self.expect(&T::Lt, "<")?;
        let t = self.chain()?;
        self.expect(&T::Parallel, "||")?;
        let e = self.chain()?;
        self.expect(&T::Gt, ">")?;
        Ok((t, e))
    }

    fn tight(&mut self) -> R<U> {
        self.nested(Self::tight_inner)
    }

    fn tight_inner(&mut self) -> R<U> {
        match self.peek().cloned() {
            Some(T::Lambda) => {
                self.pos += 1;
                let x = self.name()?;
                self.expect(&T::Colon, ":")?;
                let a = self.prop()?;
                self.expect(&T::Dot, ".")?;
                Ok(U::Lam(x, a, Box::new(self.tight()?)))
            }
            Some(b @ (T::Mu | T::MuTilde)) => {
                self.pos += 1;
                let x = self.name()?;
                self.expect(&T::Colon, ":")?;
                let a = self.prop()?;
                self.expect(&T::Dot, ".")?;
                let (t, e) = self.command()?;
                Ok(if b == T::Mu {
                    U::Mu(x, a, Box::new(t), Box::new(e))
                } else {
                    U::MuTilde(x, a, Box::new(t), Box::new(e))
                })
            }
            Some(T::Question) => {
                self.pos += 1;
                let site = self.site_after_mark()?;
                Ok(U::Goal(site, self.annot()?))
            }
            Some(T::Bang) => {
                self.pos += 1;
                let site = self.site_after_mark()?;
                Ok(U::Deleg(site, self.annot()?))
            }
            Some(T::Number(_)) => {
                let site = self.number()?;
                let annot = self.annot()?;
                self.after_site(site, annot, false)
            }
            Some(T::Referent(_)) => Ok(U::Fo(self.foterm()?)),
            Some(T::Name(n)) => {
                if matches!(self.peek_at(1), Some(T::Name(_) | T::Referent(_) | T::LParen | T::LBrack)) {
                    // two atoms or more: a first-order term (`fo_app`)
                    return Ok(U::Fo(self.foterm()?));
                }
                self.pos += 1;
                let annot = self.annot()?;
                if matches!(self.peek(), Some(T::Question | T::Bang)) {
                    return self.after_site(n, annot, true);
                }
                Ok(U::Name(n, annot))
            }
            Some(T::LParen) => {
                // `(f x) y * e`: a first-order term of two atoms or more before `*` (`fo_app`)
                let (save, peak) = (self.pos, self.peak);
                if let Ok((t, n)) = self.foterm_counted() {
                    if n >= 2 && self.peek() == Some(&T::Star) {
                        return Ok(U::Fo(t));
                    }
                }
                (self.pos, self.peak) = (save, peak);
                self.parenthesised()
            }
            Some(T::LBrack) => {
                // `[x] y * e`: only a first-order term of two atoms or more begins with `[`
                // (`fo_app`; G4 review 2.3)
                let (t, n) = self.foterm_counted()?;
                if n >= 2 {
                    return Ok(U::Fo(t));
                }
                self.fail("a proof term")
            }
            _ => self.fail("a proof term"),
        }
    }

    fn parenthesised(&mut self) -> R<U> {
        let (save, peak) = (self.pos, self.peak);
        self.expect(&T::LParen, "(")?;
        // (x:S).e, a destructor: its body extends as far as it can
        if matches!(self.peek(), Some(T::Name(_))) && self.peek_at(1) == Some(&T::Colon) {
            let x = self.name()?;
            self.pos += 1;
            if let Ok(s) = self.sort() {
                if self.eat(&T::RParen) && self.eat(&T::Dot) {
                    return Ok(U::Destruct(x, s, Box::new(self.chain()?)));
                }
            }
            (self.pos, self.peak) = (save + 1, peak);
        }
        // (u,t), a pair
        if self.starts_fatom() {
            if let Ok(u) = self.foterm() {
                if self.eat(&T::Comma) {
                    let t = self.chain()?;
                    self.expect(&T::RParen, ")")?;
                    return Ok(U::Pair(u, Box::new(t)));
                }
            }
            (self.pos, self.peak) = (save + 1, peak);
        }
        let inner = self.chain()?;
        self.expect(&T::RParen, ")")?;
        Ok(U::Group(Box::new(inner)))
    }

    // -- proof terms: the slots -----------------------------------------------------------

    fn term(&mut self, u: U) -> R<WProof> {
        self.nested(|p| p.term_inner(u))
    }

    fn term_inner(&mut self, u: U) -> R<WProof> {
        Ok(match u {
            U::Chain(l, r) => WProof::Sonc(Box::new(self.ctx(*l)?), Box::new(self.term(*r)?)),
            U::Lam(x, a, b) => {
                if reaches_chain(&b) {
                    return self.split_reading(U::Lam(x, a, b));
                }
                WProof::Lamda(x, a, Box::new(self.term(*b)?))
            }
            U::Destruct(x, s, b) if reaches_chain(&b) || matches!(*b, U::Chain(..)) => {
                return self.split_reading(U::Destruct(x, s, b));
            }
            U::Mu(x, a, t, e) => WProof::Mu(x, a, Box::new(self.term(*t)?), Box::new(self.ctx(*e)?)),
            U::Goal(n, a) => WProof::Goal(n, a),
            U::Deleg(n, a) => WProof::Deleg(n, a),
            U::Name(n, a) => WProof::Di(n, a),
            U::Pair(u, t) => WProof::Pair(u, Box::new(self.term(*t)?)),
            U::Group(g) => self.term(*g)?,
            U::MuTilde(..) | U::Laog(..) | U::Geled(..) | U::Destruct(..) | U::Fo(_) => {
                return self.fail("a proof, found a refutation or a first-order term")
            }
        })
    }

    fn ctx(&mut self, u: U) -> R<WProof> {
        self.nested(|p| p.ctx_inner(u))
    }

    fn ctx_inner(&mut self, u: U) -> R<WProof> {
        Ok(match u {
            U::Chain(l, r) => {
                let rest = Box::new(self.ctx(*r)?);
                match *l {
                    U::Fo(t) => WProof::ConsFo(t, rest),
                    other => WProof::Cons(Box::new(self.term(other)?), rest),
                }
            }
            U::Lam(x, a, b) => WProof::Admal(x, a, Box::new(self.ctx(*b)?)),
            U::MuTilde(x, a, t, e) => WProof::Mutilde(x, a, Box::new(self.term(*t)?), Box::new(self.ctx(*e)?)),
            U::Laog(n, a) => WProof::Laog(n, a),
            U::Geled(n, a) => WProof::Geled(n, a),
            U::Name(n, a) => WProof::Id(n, a),
            U::Destruct(x, s, b) => WProof::Destruct(x, s, Box::new(self.ctx(*b)?)),
            U::Group(g) => self.ctx(*g)?,
            U::Mu(..) | U::Goal(..) | U::Deleg(..) | U::Pair(..) | U::Fo(_) => {
                return self.fail("a refutation, found a proof or a first-order term")
            }
        })
    }

    /// A λ or a destructor in a proof slot whose destructor body is a `*`-chain, as first read
    /// (every destructor's body as long as it can be): in a proof slot it is the left operand of
    /// a `*` (`sonc(admal(y, A, destruct(x, S, e)), t)`), so some of the chain belongs to the
    /// proof on the right.  The chain is laid out flat, with the binders opened before each
    /// part (`flatten`), and split after the last part that still lets both sides read: the
    /// left operand as long as it can be, the proof on the right read again the same way.
    /// This is the reading Lark's resolution chooses (G4 review 2.3).
    fn split_reading(&mut self, u: U) -> R<WProof> {
        let parts = flatten(u);
        let save = self.pos;
        for j in (0..parts.len().saturating_sub(1)).rev() {
            let (Some(left), Some(rest)) = (parts.get(..=j), parts.get(j + 1..)) else {
                break;
            };
            let (Some(left), Some(rest)) = (rebuild(left.to_vec()), rebuild(rest.to_vec())) else {
                break;
            };
            let reading = self.ctx(left).and_then(|c| Ok(WProof::Sonc(Box::new(c), Box::new(self.term(rest)?))));
            self.pos = save;
            if reading.is_ok() {
                return reading;
            }
        }
        self.fail("a proof, found a refutation")
    }
}

/// A binder whose body, as first read, runs to the end of a `*`-chain: `\x:A.` or `(x:S).`.
#[derive(Clone)]
enum Opener {
    Lam(String, WProp),
    Destruct(String, WSort),
}

/// Whether a λ's or destructor's body leads, through λs and destructors, to a destructor whose
/// body is a `*`-chain.
fn reaches_chain(u: &U) -> bool {
    let mut cur = u;
    loop {
        match cur {
            U::Lam(_, _, b) => cur = b,
            U::Destruct(_, _, b) => {
                if matches!(**b, U::Chain(..)) {
                    return true;
                }
                cur = b;
            }
            _ => return false,
        }
    }
}

/// The `*`-separated parts of a λ or destructor whose destructor body is a chain, each with the
/// binders opened just before it: `\y:A.(x:S).a*\z:B.(w:T).b*c` gives
/// `[([λy, (x)], a), ([λz, (w)], b), ([], c)]`.  A λ or destructor that leads to no chain is a
/// part, not an opener.
fn flatten(u: U) -> Vec<(Vec<Opener>, U)> {
    let mut parts = Vec::new();
    let mut ops = Vec::new();
    let mut cur = u;
    loop {
        cur = match cur {
            U::Lam(x, a, b) if reaches_chain(&b) => {
                ops.push(Opener::Lam(x, a));
                *b
            }
            U::Destruct(x, s, b) if reaches_chain(&b) || matches!(*b, U::Chain(..)) => {
                ops.push(Opener::Destruct(x, s));
                *b
            }
            U::Chain(l, r) => {
                parts.push((std::mem::take(&mut ops), *l));
                *r
            }
            last => {
                parts.push((ops, last));
                return parts;
            }
        }
    }
}

/// The parts laid out by `flatten`, nested again as first read: each binder's body runs to the
/// end of the parts given.
fn rebuild(parts: Vec<(Vec<Opener>, U)>) -> Option<U> {
    let mut acc: Option<U> = None;
    for (ops, part) in parts.into_iter().rev() {
        let body = match acc.take() {
            None => part,
            Some(rest) => U::Chain(Box::new(part), Box::new(rest)),
        };
        acc = Some(ops.into_iter().rev().fold(body, |b, op| match op {
            Opener::Lam(x, a) => U::Lam(x, a, Box::new(b)),
            Opener::Destruct(x, s) => U::Destruct(x, s, Box::new(b)),
        }));
    }
    acc
}

/// Read `text` at a start symbol of the wrapper's grammar: `prop`, `sort`, `foterm`, `term`
/// or `context`.
pub fn parse_wrapper(text: &str, start: &str) -> Result<Wrapper, String> {
    let toks = lex(text)?;
    let mut p = P { toks, pos: 0, len: text.len(), depth: 0, peak: 0 };
    let out = match start {
        "prop" => Wrapper::Prop(p.prop()?),
        "sort" => Wrapper::Sort(p.sort()?),
        "foterm" => Wrapper::Term(p.foterm()?),
        "term" => {
            let u = p.chain()?;
            if p.pos != p.toks.len() {
                return p.fail("the end of the text");
            }
            Wrapper::Proof(p.term(u)?)
        }
        "context" => {
            let u = p.chain()?;
            if p.pos != p.toks.len() {
                return p.fail("the end of the text");
            }
            Wrapper::Proof(p.ctx(u)?)
        }
        _ => return Err(format!("no start symbol {start}")),
    };
    if p.pos != p.toks.len() {
        return p.fail("the end of the text");
    }
    Ok(out)
}
