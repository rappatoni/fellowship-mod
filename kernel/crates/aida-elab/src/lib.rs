//! The reader of AIDA's kernel (kernel/PLAN.md, 4.1; kernel/SPEC.org, Parts C and F).
//!
//! AI-written (Claude Opus 5.5) from kernel/SPEC.org; GPL-3.0-only.  Reads and
//! prints Fellowship's command language and its printed propositions, sorts,
//! first-order terms and proof terms, and the kernel's explicit terms; infers
//! the sorts of discourse referents; replaces derived connectives.  Its
//! output always goes to the checker (aida-kernel).
#![forbid(unsafe_code)]

pub mod cert;
pub mod close;
pub mod commands;
pub mod derived;
pub mod docenv;
pub mod dump;
pub mod elaborate;
pub mod instances;
pub mod lexer;
pub mod literal;
pub mod messages;
pub mod parser;
pub mod print;
pub mod referents;
pub mod root;
pub mod steps;
pub mod syntax;
pub mod tptp;
pub mod tree;
pub mod wrapper;

pub use commands::{parse_command, Arg, FCommand};
pub use lexer::Mode;
pub use parser::{parse_foterm, parse_proof_term, parse_prop, parse_sort, ParseError};
pub use print::Commands;
pub use syntax::{Annot, Command, Ctx, ProofTerm, Term};
