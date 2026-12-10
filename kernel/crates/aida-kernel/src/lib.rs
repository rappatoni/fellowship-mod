//! The checker of AIDA's kernel (kernel/PLAN.md, 4.1; kernel/SPEC.org, Part A).
//!
//! AI-written (Claude Opus 5.5) from kernel/SPEC.org; GPL-3.0-only.  No
//! parsing, no I/O.  The data (interned names, sorts, first-order terms and
//! propositions), Fellowship's substitution and the instance of a
//! quantifier, sort inference, the environment, and the checker of explicit
//! terms (SPEC A.3-A.6).
#![forbid(unsafe_code)]

pub mod alpha;
pub mod check;
pub mod env;
pub mod error;
pub mod infer;
pub mod store;
pub mod subst;
pub mod term;

pub use alpha::alpha_eq;
pub use check::{check_statement, Body, Logic, Refusal, Side, Site};
pub use env::Env;
pub use error::Error;
pub use infer::{check_boolean, first_order_quantifier, prop_sort, term_sort, Sigma};
pub use store::{BinOp, FoTerm, Name, Prop, PropId, Quantifier, Sort, SortId, Store, TermId};
pub use subst::{fresh_variant, inst, subst, term_subst};
pub use term::{Cmd, Ctx, SiteKind, Term};
