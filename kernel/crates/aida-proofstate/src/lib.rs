//! The proof-state engine of AIDA's kernel (kernel/PLAN.md 4.1, M7; kernel/SPEC.org Part B).
//!
//! AI-written (Claude Opus 5.5) from kernel/SPEC.org and the recorded step traces;
//! GPL-3.0-only.  A proof state is immutable: the statement, the ordered goals, the focus and
//! the fillings of the sites, from which the term is assembled on demand ([`state`]).  The
//! command layer ([`session`]) answers each command of Fellowship's language with the machine
//! payload Fellowship gives, so that the wrapper reads both alike.  A theorem enters the
//! environment only when the checker (aida-kernel) accepts its assembled term.
#![forbid(unsafe_code)]

pub mod list;
pub mod md5;
pub mod session;
pub mod state;

pub use session::Session;
pub use state::{Goal, ProofState, StepError};
