//! The checker of AIDA's kernel (kernel/PLAN.md, 4.1; kernel/SPEC.org, Part A).
//!
//! AI-written (Claude Opus 5.5) from kernel/SPEC.org; GPL-3.0-only.  No
//! parsing, no I/O.  Milestone M2 holds the data: interned names, sorts,
//! first-order terms and propositions, Fellowship's substitution and the
//! instance of a quantifier, and sort inference.
#![forbid(unsafe_code)]

pub mod env;
pub mod error;
pub mod infer;
pub mod store;
pub mod subst;

pub use env::Env;
pub use error::Error;
pub use infer::{check_boolean, prop_sort, term_sort, Sigma};
pub use store::{BinOp, FoTerm, Name, Prop, PropId, Quantifier, Sort, SortId, Store, TermId};
pub use subst::{fresh_variant, inst, subst, term_subst};
