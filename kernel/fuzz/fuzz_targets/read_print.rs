//! Any text: the reader does not panic, and what it reads prints back to
//! a text it reads as the same thing (propositions, sorts, first-order
//! terms, proof terms in the kernel's syntax and in Fellowship's).
#![no_main]

use aida_elab::messages::{parse_wording, wording};
use aida_elab::{
    parse_command, parse_foterm, parse_proof_term, parse_prop, parse_sort, print, Commands, Mode, ProofTerm,
};
use aida_kernel::Store;
use libfuzzer_sys::fuzz_target;

fn check(text: &str) {
    let mut st = Store::new();
    for mode in [Mode::Command, Mode::Printed] {
        match parse_prop(&mut st, text, mode) {
            Ok(p) => {
                let printed = print::prop(&st, p).expect("print");
                let again = parse_prop(&mut st, &printed, Mode::Printed).expect("reread a printed proposition");
                assert_eq!(again, p, "{printed}");
            }
            Err(e) => {
                let _ = parse_wording(&e);
            }
        }
        if let Ok(s) = parse_sort(&mut st, text, mode) {
            let printed = print::sort(&st, s).expect("print");
            assert_eq!(parse_sort(&mut st, &printed, Mode::Printed).expect("reread a printed sort"), s, "{printed}");
        }
        if let Ok(t) = parse_foterm(&mut st, text, mode) {
            let printed = print::term(&st, t).expect("print");
            assert_eq!(parse_foterm(&mut st, &printed, Mode::Printed).expect("reread a printed term"), t, "{printed}");
        }
    }
    let _ = parse_command(&mut st, text);
    for category in [None, Some(false), Some(true)] {
        let Ok(pt) = parse_proof_term(&mut st, text, category) else { continue };
        let is_ctx = matches!(pt, ProofTerm::Ctx(_));
        let kernel = print::proof_term(&st, &pt, Commands::Kernel).expect("print");
        let again = parse_proof_term(&mut st, &kernel, Some(is_ctx)).expect("reread the kernel's syntax");
        assert_eq!(again, pt, "{kernel}");
        let fellowship = print::proof_term(&st, &pt, Commands::Fellowship).expect("print");
        let read = parse_proof_term(&mut st, &fellowship, Some(is_ctx)).expect("reread Fellowship's printing");
        let twice = print::proof_term(&st, &read, Commands::Fellowship).expect("print");
        assert_eq!(twice, fellowship);
    }
    let _ = wording(&st, &aida_kernel::Error::Corrupt("fuzz"));
}

fuzz_target!(|data: &[u8]| {
    let Ok(text) = std::str::from_utf8(data) else { return };
    let text = text.to_owned();
    // the reader's nesting limit assumes a large stack (parser.rs, MAX_DEPTH)
    let worker = std::thread::Builder::new().stack_size(1 << 29).spawn(move || check(&text));
    if let Ok(handle) = worker {
        if let Err(panic) = handle.join() {
            std::panic::resume_unwind(panic);
        }
    }
});
