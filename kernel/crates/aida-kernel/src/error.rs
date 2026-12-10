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
    /// a name in a sort expression that is not declared of sort `type` (D-05)
    NotASort(Name),
    // -- substitution (SPEC A.3; DIVERGENCES D-07: Fellowship ends the process) --
    PredicateVariable(Name),
    // -- discourse referents (SPEC A.6) --
    ReferentSort(Name),
    ReferentConflict(Name, SortId, SortId),
    ReferentUnlisted(Name),
    ReferentKind(Name, SortId),
    // -- names --
    NameClash(Vec<Name>),
    /// `declare` or `deny` of `_` (D-06)
    AffineDeclared,
    // -- the checker (SPEC A.4, A.5; Part D) --
    /// a leaf names no visible hypothesis (conclusion) nor theorem (denial)
    HypCclMatch(Name),
    /// a leaf's proposition is not the one at hand
    NotTrivial,
    /// a first-order binder named `_` (amendment 7, D-15)
    AffineFirstOrderBinder,
    /// a cut binder or leaf `_` while `_` is declared (D-06)
    AffineInContextBug,
    /// `_F_` in minimal logic
    MinimalUndef,
    /// a witness of another sort
    TypeMismatch(TermId, SortId, SortId),
    /// the kernel's own: a constructor that neither proves nor refutes the
    /// proposition at hand (λ against no implication, ...)
    ConstructorMismatch,
    OutsideFragment,
    CutFormulaUnknown,
    InvalidStatementWrapper,
    /// the kernel's own: a binder's annotation is not the proposition (up to
    /// bound names) or the sort the rule needs
    AnnotationMismatch,
}
