//! Tokens of Fellowship's two languages (SPEC C.1, C.3, C.4).
//!
//! [`Mode::Command`] is the command language of `lexer.mll`: names are a
//! letter followed by letters, digits and `_`, or `_` alone; a referent is
//! `?` or `!` followed by such a name; comments run from `(*` to the last
//! `*)` of their line; any other character is a lexical error.
//! [`Mode::Printed`] is the language of printed propositions and terms:
//! the same names and referents, site numbers (`1.2.3`), `?` and `!`, the
//! term symbols, `_T_` and `_F_`, and the Unicode spellings.

/// Which language is being read.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Mode {
    Command,
    Printed,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub enum Tok {
    Name(String),
    Referent(String),
    Number(String),
    True,
    False,
    Forall,
    Exists,
    Type,
    Bool,
    Lambda,
    Mu,
    MuTilde,
    TrueIntro,
    FalseElim,
    LParen,
    RParen,
    LBrack,
    RBrack,
    Lt,
    Gt,
    Parallel,
    Pipe,
    Colon,
    Comma,
    Dot,
    Semi,
    Star,
    Arrow,
    Minus,
    Neg,
    And,
    Or,
    Question,
    Bang,
}

/// A token and the byte offset where it starts.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Token {
    pub tok: Tok,
    pub at: usize,
}

/// A lexical error: the offending text and where it starts.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct LexError {
    pub text: String,
    pub at: usize,
}

fn is_name_char(c: char) -> bool {
    c.is_ascii_alphanumeric() || c == '_'
}

fn keyword(word: &str) -> Option<Tok> {
    Some(match word {
        "true" => Tok::True,
        "false" => Tok::False,
        "forall" => Tok::Forall,
        "exists" => Tok::Exists,
        "type" => Tok::Type,
        "bool" => Tok::Bool,
        _ => return None,
    })
}

/// The words the command language reserves (`lexer.mll`, the keyword
/// table); they are names in printed text.
pub const COMMAND_KEYWORDS: &[&str] = &[
    "lj",
    "lk",
    "minimal",
    "full",
    "declare",
    "discard",
    "all",
    "next",
    "prev",
    "theorem",
    "moxia",
    "antitheorem",
    "deny",
    "qed",
    "checkout",
    "export",
    "proof",
    "term",
    "natural",
    "language",
    "coq",
    "pvs",
    "isabelle",
    "help",
    "undo",
    "machine",
    "quit",
    "axiom",
    "cut",
    "elim",
    "idtac",
    "focus",
    "in",
    "contraction",
    "weaken",
    "by",
    "default",
    "tacticals",
    "types",
    "terms",
    "formulae",
    "bool",
    "type",
    "forall",
    "exists",
    "true",
    "false",
    "left",
    "right",
];

pub fn lex(text: &str, mode: Mode) -> Result<Vec<Token>, LexError> {
    let mut out = Vec::new();
    let chars: Vec<(usize, char)> = text.char_indices().collect();
    let mut i = 0usize;
    let at_char = |k: usize| chars.get(k).map(|&(_, c)| c);
    let offset = |k: usize| chars.get(k).map_or(text.len(), |&(o, _)| o);
    while let Some(c) = at_char(i) {
        let at = offset(i);
        let next = at_char(i + 1);
        let push = |out: &mut Vec<Token>, tok: Tok| out.push(Token { tok, at });
        if c == ' ' || c == '\t' || c == '\n' || c == '\r' {
            i += 1;
            continue;
        }
        if mode == Mode::Command && c == '(' && next == Some('*') {
            // the longest match: up to the last "*)" before the end of the line
            let line_end = (i..chars.len()).find(|&k| at_char(k) == Some('\n')).unwrap_or(chars.len());
            let close = (i + 2..line_end.saturating_sub(1))
                .rev()
                .find(|&k| at_char(k) == Some('*') && at_char(k + 1) == Some(')'));
            if let Some(k) = close {
                i = k + 2;
                continue;
            }
            // not a comment: "(" is a parenthesis, and what follows is lexed as usual
        }
        if c.is_ascii_alphabetic() || c == '_' {
            if mode == Mode::Printed
                && c == '_'
                && next == Some('T')
                && at_char(i + 2) == Some('_')
                && !at_char(i + 3).is_some_and(is_name_char)
            {
                push(&mut out, Tok::TrueIntro);
                i += 3;
                continue;
            }
            if mode == Mode::Printed
                && c == '_'
                && next == Some('F')
                && at_char(i + 2) == Some('_')
                && !at_char(i + 3).is_some_and(is_name_char)
            {
                push(&mut out, Tok::FalseElim);
                i += 3;
                continue;
            }
            let start = i;
            if c == '_' {
                i += 1; // "_" alone is a name; "_x" is "_" then "x"
            } else {
                while at_char(i).is_some_and(is_name_char) {
                    i += 1;
                }
            }
            let word: String = chars.get(start..i).unwrap_or(&[]).iter().map(|&(_, ch)| ch).collect();
            push(&mut out, keyword(&word).unwrap_or(Tok::Name(word)));
            continue;
        }
        if (c == '?' || c == '!') && next.is_some_and(|n| n.is_ascii_alphabetic()) {
            let start = i;
            i += 1;
            while at_char(i).is_some_and(is_name_char) {
                i += 1;
            }
            let word: String = chars.get(start..i).unwrap_or(&[]).iter().map(|&(_, ch)| ch).collect();
            push(&mut out, Tok::Referent(word));
            continue;
        }
        if mode == Mode::Printed && c.is_ascii_digit() {
            let start = i;
            loop {
                while at_char(i).is_some_and(|d| d.is_ascii_digit()) {
                    i += 1;
                }
                if at_char(i) == Some('.') && at_char(i + 1).is_some_and(|d| d.is_ascii_digit()) {
                    i += 1;
                } else {
                    break;
                }
            }
            let word: String = chars.get(start..i).unwrap_or(&[]).iter().map(|&(_, ch)| ch).collect();
            push(&mut out, Tok::Number(word));
            continue;
        }
        let two = |a: char, b: char| c == a && next == Some(b);
        let (tok, len) = if mode == Mode::Printed && c == ';' && next == Some(':') && at_char(i + 2) == Some('\'') {
            (Tok::MuTilde, 3)
        } else if mode == Mode::Printed && two(';', ':') {
            (Tok::Mu, 2)
        } else if mode == Mode::Printed && c == 'μ' && next == Some('\'') {
            (Tok::MuTilde, 2)
        } else if mode == Mode::Printed && c == 'μ' {
            (Tok::Mu, 1)
        } else if two('-', '>') {
            (Tok::Arrow, 2)
        } else if two('|', '|') && mode == Mode::Printed {
            (Tok::Parallel, 2)
        } else if two('/', '\\') {
            (Tok::And, 2)
        } else if two('\\', '/') {
            (Tok::Or, 2)
        } else if mode == Mode::Printed && (c == '\\' || c == 'λ') {
            (Tok::Lambda, 1)
        } else {
            let tok = match c {
                '(' => Tok::LParen,
                ')' => Tok::RParen,
                '[' => Tok::LBrack,
                ']' => Tok::RBrack,
                ':' => Tok::Colon,
                ',' => Tok::Comma,
                '.' => Tok::Dot,
                '-' => Tok::Minus,
                '~' | '¬' => Tok::Neg,
                '|' => Tok::Pipe,
                ';' if mode == Mode::Command => Tok::Semi,
                '<' if mode == Mode::Printed => Tok::Lt,
                '>' if mode == Mode::Printed => Tok::Gt,
                '*' if mode == Mode::Printed => Tok::Star,
                '?' if mode == Mode::Printed => Tok::Question,
                '!' if mode == Mode::Printed => Tok::Bang,
                '⊤' if mode == Mode::Printed => Tok::True,
                '⊥' if mode == Mode::Printed => Tok::False,
                '∀' if mode == Mode::Printed => Tok::Forall,
                '∃' if mode == Mode::Printed => Tok::Exists,
                '⇒' | '→' if mode == Mode::Printed => Tok::Arrow,
                '∧' if mode == Mode::Printed => Tok::And,
                '∨' if mode == Mode::Printed => Tok::Or,
                _ => return Err(LexError { text: c.to_string(), at }),
            };
            (tok, 1)
        };
        push(&mut out, tok);
        i += len;
    }
    Ok(out)
}
