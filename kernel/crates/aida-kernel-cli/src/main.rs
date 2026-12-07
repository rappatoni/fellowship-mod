//! `aida-kernel`: command-line access to the kernel, for tests, benchmarks
//! and the audit (kernel/PLAN.md, 4.1).  AI-written (Claude Opus 5.5);
//! GPL-3.0-only.
//!
//! Line protocol (one input per line on standard input, one answer per line
//! on standard output, `OK ...` or `ERR ...`):
//!
//! ```text
//! aida-kernel parse prop|sort|term|proof [--command]   the parse tree (dump.rs)
//! aida-kernel parse command    a command of Fellowship's command language: its verb
//! aida-kernel print prop|sort|term|proof [--kernel]    the text printed back
//! aida-kernel subst        PROP<TAB>NAME<TAB>TERM: Fellowship's substitution
//! aida-kernel inst         PROP<TAB>TERM: the instance of a quantifier (amendment 7)
//! aida-kernel check [--recorded] [--timing N] FILE.cert...   check certificates (SPEC E.1)
//! aida-kernel close|steps|tptp [--recorded] [--axioms-only] FILE.cert   the audit's tools (§7)
//! aida-kernel script       a Fellowship script: the declarations, statements
//!                          and cut formulas checked (SPEC A.3, A.6, A.7);
//!                          other commands answer SKIP; `#reset` empties the
//!                          environment, `#vars x:S,y:T` gives the open
//!                          theorem's current variables (the goal's)
//! ```

use std::io::{self, BufRead, Write};
use std::process::ExitCode;

use aida_elab::messages::{parse_wording, wording};
use aida_elab::referents::referent_env;
use aida_elab::{
    dump, parse_command, parse_foterm, parse_proof_term, parse_prop, parse_sort, print, Arg, Commands, Mode,
};
use aida_kernel::{inst, subst, Env, Error, Name, SortId, Store};

fn err_text(st: &Store, e: &Error) -> String {
    wording(st, e).unwrap_or_else(|_| format!("{e:?}"))
}

fn one_line(text: &str) -> String {
    text.replace('\n', " ")
}

/// One answer for `parse` or `print`.
fn read_and_show(st: &mut Store, what: &str, text: &str, mode: Mode, show: &str) -> String {
    let parsed: Result<String, String> = match what {
        "prop" => parse_prop(st, text, mode).map_err(|e| parse_wording(&e)).and_then(|p| {
            if show == "parse" { dump::prop(st, p) } else { print::prop(st, p) }.map_err(|e| err_text(st, &e))
        }),
        "sort" => parse_sort(st, text, mode).map_err(|e| parse_wording(&e)).and_then(|s| {
            if show == "parse" { dump::sort(st, s) } else { print::sort(st, s) }.map_err(|e| err_text(st, &e))
        }),
        "term" => parse_foterm(st, text, mode).map_err(|e| parse_wording(&e)).and_then(|t| {
            if show == "parse" { dump::term(st, t) } else { print::term(st, t) }.map_err(|e| err_text(st, &e))
        }),
        "proof" => parse_proof_term(st, text, None).map_err(|e| parse_wording(&e)).and_then(|pt| {
            let r = match show {
                "parse" => dump::proof_term(st, &pt),
                "print-kernel" => print::proof_term(st, &pt, Commands::Kernel),
                _ => print::proof_term(st, &pt, Commands::Fellowship),
            };
            r.map_err(|e| err_text(st, &e))
        }),
        "command" => parse_command(st, text)
            .map(|c| format!("{} ({} argument(s))", c.verb, c.args.len()))
            .map_err(|e| parse_wording(&e)),
        other => Err(format!("unknown category {other}")),
    };
    match parsed {
        Ok(s) => format!("OK {s}"),
        Err(e) => format!("ERR {}", one_line(&e)),
    }
}

fn subst_line(st: &mut Store, line: &str, instance: bool) -> String {
    let fields: Vec<&str> = line.split('\t').collect();
    let result = (|| -> Result<String, String> {
        match (instance, fields.as_slice()) {
            (false, [p, n, t]) => {
                let p = parse_prop(st, p, Mode::Printed).map_err(|e| parse_wording(&e))?;
                let n = st.name(n.trim()).map_err(|e| err_text(st, &e))?;
                let t = parse_foterm(st, t, Mode::Printed).map_err(|e| parse_wording(&e))?;
                let r = subst(st, p, n, t).map_err(|e| err_text(st, &e))?;
                print::prop(st, r).map_err(|e| err_text(st, &e))
            }
            (true, [p, t]) => {
                let p = parse_prop(st, p, Mode::Printed).map_err(|e| parse_wording(&e))?;
                let t = parse_foterm(st, t, Mode::Printed).map_err(|e| parse_wording(&e))?;
                match inst(st, p, t).map_err(|e| err_text(st, &e))? {
                    Some(r) => print::prop(st, r).map_err(|e| err_text(st, &e)),
                    None => Err("not a quantifier".into()),
                }
            }
            _ => Err("wrong number of fields".into()),
        }
    })();
    match result {
        Ok(s) => format!("OK {s}"),
        Err(e) => format!("ERR {}", one_line(&e)),
    }
}

/// The state of `script`: the declarations and the open theorem's
/// variables (its referents; later steps are not followed).
struct Script {
    env: Env,
    open: Option<Vec<(Name, SortId)>>,
    vars: Vec<(Name, SortId)>,
}

fn script_line(st: &mut Store, sc: &mut Script, line: &str) -> String {
    if line == "#reset" {
        *sc = Script { env: Env::new(), open: None, vars: Vec::new() };
        return "OK".into();
    }
    if let Some(list) = line.strip_prefix("#vars") {
        let mut vars = Vec::new();
        for item in list.split(',').map(str::trim).filter(|i| !i.is_empty()) {
            let Some((n, s)) = item.split_once(':') else {
                return format!("ERR bad #vars item {item}");
            };
            let n = match st.name(n.trim()) {
                Ok(n) => n,
                Err(e) => return format!("ERR {}", err_text(st, &e)),
            };
            match parse_sort(st, s, Mode::Printed) {
                Ok(s) => vars.push((n, s)),
                Err(e) => return format!("ERR {}", parse_wording(&e)),
            }
        }
        sc.vars = vars;
        return "OK".into();
    }
    let cmd = match parse_command(st, line) {
        Ok(c) => c,
        Err(e) => return format!("ERR {}", parse_wording(&e)),
    };
    let result: Result<(), Error> = match (cmd.verb.as_str(), cmd.args.as_slice()) {
        ("declare", [Arg::LabeledSort(names, s)]) if sc.open.is_none() => sc.env.declare_sorts(st, names, *s),
        ("declare", [Arg::LabeledProp(names, p)]) if sc.open.is_none() => match names.as_slice() {
            [n] => sc.env.declare_axiom(st, *n, *p),
            _ => return "SKIP".into(),
        },
        ("deny", [Arg::LabeledProp(names, p)]) if sc.open.is_none() => match names.as_slice() {
            [n] => sc.env.deny(st, *n, *p),
            _ => return "SKIP".into(),
        },
        ("theorem" | "antitheorem", [arg]) if sc.open.is_none() => {
            let (p, given) = match arg {
                Arg::LabeledProp(names, p) if names.len() == 1 => (*p, None),
                Arg::LabeledRefProp(names, refs, p) if names.len() == 1 => (*p, Some(refs.clone())),
                _ => return "SKIP".into(),
            };
            let checked = referent_env(st, p, given.as_deref(), &sc.env.sign)
                .and_then(|refs| sc.env.check_statement(st, p, &refs).map(|()| refs));
            match checked {
                Ok(refs) => {
                    sc.open = Some(refs);
                    Ok(())
                }
                Err(e) => Err(e),
            }
        }
        ("cut", [Arg::Formula(p), Arg::Ident(_)]) => match &sc.open {
            Some(refs) => {
                let mut scope = refs.clone();
                scope.extend(sc.vars.iter().copied());
                sc.env.check_statement(st, *p, &scope)
            }
            None => return "SKIP".into(),
        },
        ("qed" | "discard theorem" | "discard all", _) => {
            sc.open = None;
            sc.vars.clear();
            if cmd.verb == "discard all" {
                sc.env = Env::new();
            }
            return "SKIP".into();
        }
        _ => return "SKIP".into(),
    };
    match result {
        Ok(()) => "OK".into(),
        Err(e) => format!("ERR {}", one_line(&err_text(st, &e))),
    }
}

fn certificates(args: &[String]) -> Result<(), String> {
    use aida_elab::root::Origin;
    const USAGE: &str = "usage: aida-kernel check [--recorded] [--timing N] FILE.cert ...";
    let mut origin = Origin::Caller;
    // --timing N: check each certificate N times from its text in memory (parse, read,
    // check, compare; a fresh store each time) and print the elapsed microseconds
    let mut timing: Option<usize> = None;
    let mut files = Vec::new();
    let mut it = args.iter();
    while let Some(a) = it.next() {
        match a.as_str() {
            "--recorded" => origin = Origin::Fellowship,
            "--timing" => {
                let n = it.next().and_then(|n| n.parse().ok()).filter(|&n: &usize| n > 0);
                timing = Some(n.ok_or_else(|| USAGE.to_owned())?);
            }
            _ => files.push(a),
        }
    }
    if files.is_empty() {
        return Err(USAGE.into());
    }
    let mut failed = 0;
    for file in files {
        let text = match std::fs::read_to_string(file) {
            Ok(text) => text,
            Err(e) => {
                failed += 1;
                eprintln!("{file}: FAIL {e}");
                continue;
            }
        };
        let mut times = Vec::new();
        let mut result = aida_elab::cert::check_certificate(&text, origin);
        for _ in 0..timing.unwrap_or(0) {
            let start = std::time::Instant::now();
            result = aida_elab::cert::check_certificate(&text, origin);
            times.push(start.elapsed().as_micros().to_string());
        }
        match result {
            Ok(msg) if timing.is_some() => println!("{file}: {msg} (us: {})", times.join(",")),
            Ok(msg) => println!("{file}: {msg}"),
            Err(why) => {
                failed += 1;
                eprintln!("{file}: FAIL {why}");
            }
        }
    }
    if failed == 0 {
        Ok(())
    } else {
        Err(format!("{failed} certificate(s) failed"))
    }
}

/// The audit's tools (kernel/PLAN.md §7): `close` writes the closed certificate,
/// `steps` the Fellowship script that builds a (closed) certificate's term, `tptp` its
/// TPTP problem (`--axioms-only`: without the conjecture).
fn audit_tool(op: &str, args: &[String]) -> Result<(), String> {
    use aida_elab::root::Origin;
    let mut origin = Origin::Caller;
    let mut axioms_only = false;
    let mut file = None;
    for a in args {
        match a.as_str() {
            "--recorded" => origin = Origin::Fellowship,
            "--axioms-only" if op == "tptp" => axioms_only = true,
            _ if file.is_none() => file = Some(a),
            _ => return Err(format!("usage: aida-kernel {op} [--recorded] FILE.cert")),
        }
    }
    let file = file.ok_or_else(|| format!("usage: aida-kernel {op} [--recorded] FILE.cert"))?;
    let text = std::fs::read_to_string(file).map_err(|e| format!("{file}: {e}"))?;
    let out = match op {
        "close" => aida_elab::close::close_certificate(&text, origin),
        "steps" => aida_elab::steps::fellowship_script(&text, origin),
        _ => aida_elab::tptp::tptp_problem(&text, origin, axioms_only),
    }
    .map_err(|e| format!("{file}: {e}"))?;
    print!("{out}");
    Ok(())
}

fn run(args: &[String]) -> Result<(), String> {
    if let Some((op, rest)) = args.split_first() {
        if op == "check" {
            return certificates(rest);
        }
        if matches!(op.as_str(), "close" | "steps" | "tptp") {
            return audit_tool(op, rest);
        }
    }
    let stdin = io::stdin();
    let stdout = io::stdout();
    let mut out = io::BufWriter::new(stdout.lock());
    let mut st = Store::new();
    let op = args.first().map(String::as_str).unwrap_or("");
    let what = args.get(1).map(String::as_str).unwrap_or("");
    let flag = |f: &str| args.iter().any(|a| a == f);
    let mut sc = Script { env: Env::new(), open: None, vars: Vec::new() };
    for line in stdin.lock().lines() {
        let line = line.map_err(|e| e.to_string())?;
        let answer = match op {
            "parse" => {
                let mode = if flag("--command") { Mode::Command } else { Mode::Printed };
                read_and_show(&mut st, what, &line, mode, "parse")
            }
            "print" => {
                let show = if flag("--kernel") { "print-kernel" } else { "print" };
                read_and_show(&mut st, what, &line, Mode::Printed, show)
            }
            "subst" => subst_line(&mut st, &line, false),
            "inst" => subst_line(&mut st, &line, true),
            "script" => script_line(&mut st, &mut sc, &line),
            other => return Err(format!("unknown operation {other:?}; see the source's header")),
        };
        writeln!(out, "{answer}").map_err(|e| e.to_string())?;
    }
    out.flush().map_err(|e| e.to_string())
}

fn main() -> ExitCode {
    let args: Vec<String> = std::env::args().skip(1).collect();
    // deep terms: parse and print on a thread with a large stack
    let worker = std::thread::Builder::new().stack_size(1 << 30).spawn(move || run(&args));
    let result = match worker {
        Ok(handle) => handle.join().unwrap_or_else(|_| Err("the worker thread failed".into())),
        Err(e) => Err(e.to_string()),
    };
    match result {
        Ok(()) => ExitCode::SUCCESS,
        Err(e) => {
            eprintln!("aida-kernel: {e}");
            ExitCode::FAILURE
        }
    }
}
