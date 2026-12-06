//! Refusals, named by their codes in SPEC Part D, with their data.

use crate::store::{Name, PropId, SortId, TermId};

#[derive(Clone, PartialEq, Eq, Debug)]
pub enum Error {
    /// An id that is not in the store, or a store that is full: a bug in
    /// the caller, reported, never a panic.
    Corrupt(&'static str),
    // -- sorts (SPEC A.3) --
    Undefined(Name),
    NotAFun(TermId, SortId),
    FunApplyErr(TermId, SortId, TermId, SortId),
    NotAPred(PropId, SortId),
    PredApplyErr(PropId, SortId, TermId, SortId),
    PropKind(PropId, SortId),
    PropNotSort(Name),
    // -- substitution (SPEC A.3; DIVERGENCES D-07: Fellowship ends the process) --
    PredicateVariable(Name),
    // -- discourse referents (SPEC A.6) --
    ReferentSort(Name),
    ReferentConflict(Name, SortId, SortId),
    ReferentUnlisted(Name),
    ReferentKind(Name, SortId),
    // -- names --
    NameClash(Vec<Name>),
}
