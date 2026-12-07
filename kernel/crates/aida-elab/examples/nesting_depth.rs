//! The least nesting limit (SPEC C.1, `parser::MAX_DEPTH`) under which the reader reads a
//! certificate's `term` line: `cargo run --release --example nesting_depth FILE.cert`.
#![allow(clippy::unwrap_used, clippy::expect_used, clippy::panic, clippy::indexing_slicing)]

use aida_elab::lexer::Mode;
use aida_elab::parser::{Parser, MAX_DEPTH};
use aida_kernel::Store;

fn reads(text: &str, depth: usize) -> bool {
    let mut st = Store::new();
    let mut p = Parser::new(&mut st, text, Mode::Printed).unwrap().with_max_depth(depth);
    p.proof_term(None).is_ok() && p.finish().is_ok()
}

fn main() {
    let path = std::env::args().nth(1).expect("FILE.cert");
    let text = std::fs::read_to_string(path).unwrap();
    let term = text.lines().find_map(|l| l.strip_prefix("term ")).expect("a term line").to_owned();
    let worker = std::thread::Builder::new().stack_size(1 << 30).spawn(move || {
        assert!(reads(&term, MAX_DEPTH), "not read under the limit {MAX_DEPTH}");
        let (mut lo, mut hi) = (1, MAX_DEPTH);
        while lo < hi {
            let mid = (lo + hi) / 2;
            if reads(&term, mid) {
                hi = mid;
            } else {
                lo = mid + 1;
            }
        }
        println!("least nesting limit that reads the term: {lo} (the limit is {MAX_DEPTH})");
    });
    worker.unwrap().join().unwrap();
}
