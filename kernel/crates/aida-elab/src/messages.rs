//! Fellowship's wording of the kernel's refusals (SPEC Part D), for
//! comparing with Fellowship's answers.  The wrapper words them for people
//! (`wrap/messages.py`, M7); this copy serves the tests.

use aida_kernel::{Error, Store};

use crate::parser::ParseError;
use crate::print::{prop, sort, term};

pub fn wording(st: &Store, e: &Error) -> Result<String, Error> {
    wording_in(st, e, false)
}

/// The wording Fellowship's payload gives in quiet mode (`machine quiet on`): its messages are
/// formatted when the payload is printed, and then sorts are printed with `→` (found at M7).
pub fn wording_quiet(st: &Store, e: &Error) -> Result<String, Error> {
    wording_in(st, e, true)
}

fn wording_in(st: &Store, e: &Error, quiet: bool) -> Result<String, Error> {
    let sort = |st: &Store, s: aida_kernel::SortId| -> Result<String, Error> {
        let text = sort(st, s)?;
        Ok(if quiet { text.replace("->", "\u{2192}") } else { text })
    };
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
        Error::NotASort(n) => format!("{} is not a sort: only a name declared of type type is a sort.", st.text(*n)?),
        Error::AffineDeclared => "_ cannot be declared: it is the name for an unused binder.".to_owned(),
        Error::PredicateVariable(n) => format!(
            "The propositional variable {} (over propositions, predicates or sorts) is neither instantiated nor introduced by the kernel (DIVERGENCES D-07, D-20).",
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
        Error::HypCclMatch(n) => format!("{} is neither in your hypothesis nor in your conclusion.", st.text(*n)?),
        Error::NotTrivial => "This is not trivial. Work some more.".to_owned(),
        Error::AffineFirstOrderBinder => "A first-order variable cannot be named _.".to_owned(),
        Error::AffineInContextBug => "Internal bug: affine binder '_' leaked into the usable context.".to_owned(),
        Error::MinimalUndef => "Nothing to do in minimal logic.".to_owned(),
        Error::TypeMismatch(t, s, s2) => format!(
            "Term {} of type {} does not match the type {}.",
            term(st, *t)?,
            sort(st, *s)?,
            sort(st, *s2)?
        ),
        Error::OutsideFragment => "This proof constructor is outside AIDA's fragment.".to_owned(),
        Error::CutFormulaUnknown => "The command's formula cannot be inferred.".to_owned(),
        Error::InvalidStatementWrapper => "The recorded wrapper does not match the statement.".to_owned(),
        Error::ConstructorMismatch => {
            "This constructor neither proves nor refutes the proposition at hand.".to_owned()
        }
        Error::AnnotationMismatch => "The binder's annotation is not the proposition at hand.".to_owned(),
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
