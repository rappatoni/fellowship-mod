//! Fellowship's wording of the kernel's refusals (SPEC Part D), for
//! comparing with Fellowship's answers.  The wrapper words them for people
//! (`wrap/messages.py`, M7); this copy serves the tests.

use aida_kernel::{Error, Store};

use crate::parser::ParseError;
use crate::print::{prop, sort, term};

pub fn wording(st: &Store, e: &Error) -> Result<String, Error> {
    Ok(match e {
        Error::Corrupt(what) => format!("Internal error: {what}"),
        Error::Undefined(n) => format!("Symbol {} undefined", st.text(*n)?),
        Error::NotAFun(t, s) => format!(
            "Term {} of type {} is not a function, it cannot be applied.",
            term(st, *t)?,
            sort(st, *s)?
        ),
        Error::FunApplyErr(f, fs, a, as_) => format!(
            "Function {} of type {} cannot be applied to {} of type {}.",
            term(st, *f)?,
            sort(st, *fs)?,
            term(st, *a)?,
            sort(st, *as_)?
        ),
        Error::NotAPred(p, s) => format!(
            "Proposition {} of type {} is not a predicate, it cannot be applied.",
            prop(st, *p)?,
            sort(st, *s)?
        ),
        Error::PredApplyErr(p, ps, t, ts) => format!(
            "Predicate {} of type {} cannot be applied to {} of type {}.",
            prop(st, *p)?,
            sort(st, *ps)?,
            term(st, *t)?,
            sort(st, *ts)?
        ),
        Error::PropKind(p, s) => format!("Proposition {} of type {} is not a boolean.", prop(st, *p)?, sort(st, *s)?),
        Error::PropNotSort(n) => format!("{} is a proposition, not a sort.", st.text(*n)?),
        Error::PredicateVariable(n) => format!(
            "The propositional variable {} cannot be instantiated (Fellowship ends the process here, DIVERGENCES D-07).",
            st.text(*n)?
        ),
        Error::ReferentSort(n) => {
            let n = st.text(*n)?;
            format!("The sort of the referent {n} cannot be inferred: give it, as in [{n}:SORT].")
        }
        Error::ReferentConflict(n, a, b) => format!(
            "The referent {} is used with the sort {} and with the sort {}.",
            st.text(*n)?,
            sort(st, *a)?,
            sort(st, *b)?
        ),
        Error::ReferentUnlisted(n) => {
            format!("The referent {} is missing from the theorem's referent environment.", st.text(*n)?)
        }
        Error::ReferentKind(n, s) => format!(
            "The referent {} has the sort {}: a referent stands for an individual or a function, not a proposition or a sort.",
            st.text(*n)?,
            sort(st, *s)?
        ),
        Error::NameClash(names) => match names.as_slice() {
            [one] => format!("A symbol named {} is already defined. Be more imaginative !", st.text(*one)?),
            many => {
                let texts: Result<Vec<&str>, Error> = many.iter().map(|n| st.text(*n)).collect();
                format!("Symbols named {} are already defined. Be more imaginative !", texts?.join(","))
            }
        },
    })
}

/// Fellowship's wording of a parse error (SPEC Part D, `main.ml:85`).
pub fn parse_wording(e: &ParseError) -> String {
    match e {
        ParseError::Lexical { text, .. } => format!("Parse error: {text}"),
        ParseError::Syntax { .. } => "Parse error: syntactical analysis.".to_owned(),
        ParseError::Store(_) => "Internal error".to_owned(),
    }
}
