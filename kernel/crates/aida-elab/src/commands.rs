//! Fellowship's command language (SPEC C.2, `parser.mly`): an instruction
//! or a step and its arguments, ending with `.`.

use aida_kernel::{Name, PropId, SortId, Store, TermId};

use crate::lexer::{Mode, Tok};
use crate::parser::{ParseError, Parser};

#[derive(Clone, PartialEq, Eq, Debug)]
pub enum Arg {
    Left,
    Right,
    Ident(Name),
    /// `(P)`
    Formula(PropId),
    /// `[t]`
    Expression(TermId),
    /// `x, y : S`
    LabeledSort(Vec<Name>, SortId),
    /// `x : (P)`
    LabeledProp(Vec<Name>, PropId),
    /// `x : [?r:S, ?s] (P)`
    LabeledRefProp(Vec<Name>, Vec<(Name, Option<SortId>)>, PropId),
    Prover(String),
}

/// A command: its verb (`declare`, `by default`, `discard all`, ...) and
/// its arguments.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct FCommand {
    pub verb: String,
    pub args: Vec<Arg>,
}

/// Verbs of one word, and the first words of verbs of several.
const VERBS: &[&str] = &[
    "lj",
    "lk",
    "minimal",
    "full",
    "declare",
    "theorem",
    "deny",
    "antitheorem",
    "next",
    "prev",
    "qed",
    "checkout",
    "export",
    "undo",
    "discard",
    "quit",
    "machine",
    "help",
    "axiom",
    "cut",
    "elim",
    "by",
    "idtac",
    "focus",
    "contraction",
    "weaken",
    "moxia",
];

impl<'s> Parser<'s> {
    fn word(&self) -> Option<String> {
        match self.peek_tok() {
            Some(Tok::Name(w)) => Some(w.clone()),
            Some(Tok::True) => Some("true".into()),
            Some(Tok::False) => Some("false".into()),
            Some(Tok::Forall) => Some("forall".into()),
            Some(Tok::Exists) => Some("exists".into()),
            Some(Tok::Type) => Some("type".into()),
            Some(Tok::Bool) => Some("bool".into()),
            _ => None,
        }
    }

    fn eat_word(&mut self, w: &str) -> bool {
        if self.word().as_deref() == Some(w) {
            self.advance();
            true
        } else {
            false
        }
    }

    fn verb(&mut self) -> Result<String, ParseError> {
        let Some(first) = self.word().filter(|w| VERBS.contains(&w.as_str())) else {
            return self.syntax_error("an instruction or a step");
        };
        self.advance();
        let verb = match first.as_str() {
            "discard" => {
                if self.eat_word("all") {
                    "discard all".to_owned()
                } else if self.eat_word("theorem") {
                    "discard theorem".to_owned()
                } else {
                    return self.syntax_error("all or theorem");
                }
            }
            "by" => {
                if self.eat_word("default") {
                    "by default".to_owned()
                } else {
                    return self.syntax_error("default");
                }
            }
            "elim" if self.eat_word("in") => "elim in".to_owned(),
            "checkout" if self.eat_word("proof") => {
                if self.eat_word("term") {
                    "checkout proof term".to_owned()
                } else {
                    return self.syntax_error("term");
                }
            }
            "export" => {
                if self.eat_word("natural") && self.eat_word("language") {
                    "export natural language".to_owned()
                } else {
                    return self.syntax_error("natural language");
                }
            }
            other => other.to_owned(),
        };
        Ok(verb)
    }

    fn varlist(&mut self) -> Result<Vec<Name>, ParseError> {
        let mut names = vec![self.name_arg()?];
        while self.eat_tok(&Tok::Comma) {
            names.push(self.name_arg()?);
        }
        Ok(names)
    }

    fn arg(&mut self) -> Result<Arg, ParseError> {
        for (w, a) in [("left", Arg::Left), ("right", Arg::Right)] {
            if self.eat_word(w) {
                return Ok(a);
            }
        }
        for w in ["coq", "pvs", "isabelle"] {
            if self.eat_word(w) {
                return Ok(Arg::Prover(w.to_owned()));
            }
        }
        if self.eat_tok(&Tok::LParen) {
            let p = self.prop()?;
            self.expect_tok(&Tok::RParen, ")")?;
            return Ok(Arg::Formula(p));
        }
        if self.eat_tok(&Tok::LBrack) {
            let t = self.foterm()?;
            self.expect_tok(&Tok::RBrack, "]")?;
            return Ok(Arg::Expression(t));
        }
        if !self.at_ident() {
            return self.syntax_error("an argument");
        }
        if !matches!(self.peek_tok_at(1), Some(Tok::Comma) | Some(Tok::Colon)) {
            return Ok(Arg::Ident(self.name_arg()?));
        }
        let names = self.varlist()?;
        self.expect_tok(&Tok::Colon, ":")?;
        if self.eat_tok(&Tok::LParen) {
            let p = self.prop()?;
            self.expect_tok(&Tok::RParen, ")")?;
            return Ok(Arg::LabeledProp(names, p));
        }
        if self.peek_tok() == Some(&Tok::LBrack) && matches!(self.peek_tok_at(1), Some(Tok::Referent(_))) {
            self.advance();
            let mut refs = Vec::new();
            loop {
                let Some(Tok::Referent(r)) = self.peek_tok().cloned() else {
                    return self.syntax_error("a referent");
                };
                self.advance();
                let r = self.store().name(&r)?;
                let s = if self.eat_tok(&Tok::Colon) { Some(self.sort()?) } else { None };
                refs.push((r, s));
                if !self.eat_tok(&Tok::Comma) {
                    break;
                }
            }
            self.expect_tok(&Tok::RBrack, "]")?;
            self.expect_tok(&Tok::LParen, "(")?;
            let p = self.prop()?;
            self.expect_tok(&Tok::RParen, ")")?;
            return Ok(Arg::LabeledRefProp(names, refs, p));
        }
        Ok(Arg::LabeledSort(names, self.sort()?))
    }

    fn fcommand(&mut self) -> Result<FCommand, ParseError> {
        let verb = self.verb()?;
        let mut args = Vec::new();
        while !matches!(self.peek_tok(), Some(Tok::Dot) | Some(Tok::Semi) | None) {
            args.push(self.arg()?);
        }
        if self.peek_tok() == Some(&Tok::Semi) {
            // the tacticals are not ported (DIVERGENCES D-10)
            return self.syntax_error("a step without tacticals");
        }
        self.expect_tok(&Tok::Dot, ".")?;
        Ok(FCommand { verb, args })
    }
}

/// One command of Fellowship's command language.
pub fn parse_command(st: &mut Store, text: &str) -> Result<FCommand, ParseError> {
    let mut p = Parser::new(st, text, Mode::Command)?;
    let c = p.fcommand()?;
    p.finish()?;
    Ok(c)
}
