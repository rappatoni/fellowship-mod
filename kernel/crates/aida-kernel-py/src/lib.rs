//! The Python module `aida_kernel` (kernel/PLAN.md 4.1, 4.3; M5), built with maturin
//! (`make kernel`).  AI-written (Claude Opus 5.5); GPL-3.0-only.
//!
//! Every call runs the kernel on a thread of its own with a deep stack (1 GiB of address
//! space, as the command-line tool), detached from the interpreter, so a deeply nested text or
//! term (plan item 23: a 100,000-node chain) neither overflows the caller's stack nor holds the
//! interpreter lock; the trees handed back are built on that thread, and the kernel's own data
//! is released there too.  The kernel does not panic (clippy denies it); if a thread ends
//! abnormally anyway, the caller gets `RuntimeError`, not a crash.
//!
//! Trees cross the boundary as nested tuples tagged with the names of the wrapper's classes
//! (`core/ac/prop.py`, `core/ac/ast.py`); `core/ac/kernel_tree.py` turns them into objects.

use aida_elab::wrapper::{parse_wrapper, WOp, WProof, WProp, WSort, WTerm, Wrapper};
use pyo3::exceptions::{PyRuntimeError, PyValueError};
use pyo3::prelude::*;
use pyo3::types::{PyString, PyTuple};

/// The stack of the kernel's thread (address space; pages are used only as needed).
const STACK: usize = 1 << 30;

/// Runs `f` on a thread with a deep stack, the interpreter released meanwhile.
fn on_deep_stack<T: Send + 'static>(py: Python<'_>, f: impl FnOnce() -> T + Send + 'static) -> PyResult<T> {
    py.detach(|| {
        let thread = std::thread::Builder::new()
            .name("aida-kernel".into())
            .stack_size(STACK)
            .spawn(f)
            .map_err(|e| PyRuntimeError::new_err(format!("the kernel's thread did not start: {e}")))?;
        thread.join().map_err(|_| PyRuntimeError::new_err("the kernel's thread ended abnormally"))
    })
}

type Obj<'py> = Bound<'py, PyAny>;

fn tag<'py>(py: Python<'py>, name: &str, mut items: Vec<Obj<'py>>) -> PyResult<Obj<'py>> {
    items.insert(0, PyString::new(py, name).into_any());
    Ok(PyTuple::new(py, items)?.into_any())
}

fn text<'py>(py: Python<'py>, s: &str) -> Obj<'py> {
    PyString::new(py, s).into_any()
}

fn sort<'py>(py: Python<'py>, s: &WSort) -> PyResult<Obj<'py>> {
    match s {
        WSort::Set => tag(py, "SSet", vec![]),
        WSort::Prop => tag(py, "SProp", vec![]),
        WSort::Sym(n) => tag(py, "SSym", vec![text(py, n)]),
        WSort::Arr(a, b) => tag(py, "SArr", vec![sort(py, a)?, sort(py, b)?]),
    }
}

fn term<'py>(py: Python<'py>, t: &WTerm) -> PyResult<Obj<'py>> {
    match t {
        WTerm::Sym(n) => tag(py, "TSym", vec![text(py, n)]),
        WTerm::App(f, a) => tag(py, "TApp", vec![term(py, f)?, term(py, a)?]),
    }
}

fn prop<'py>(py: Python<'py>, p: &WProp) -> PyResult<Obj<'py>> {
    match p {
        WProp::True => tag(py, "PTrue", vec![]),
        WProp::False => tag(py, "PFalse", vec![]),
        WProp::Sym(n) => tag(py, "PSym", vec![text(py, n)]),
        WProp::App(q, t) => tag(py, "PApp", vec![prop(py, q)?, term(py, t)?]),
        WProp::Neg(a) => tag(py, "PNeg", vec![prop(py, a)?]),
        WProp::CoNeg(a) => tag(py, "PCoNeg", vec![prop(py, a)?]),
        WProp::Bin(op, a, b) => {
            let op = match op {
                WOp::Imp => "->",
                WOp::Minus => "-",
            };
            tag(py, "PBin", vec![prop(py, a)?, text(py, op), prop(py, b)?])
        }
        WProp::Quant(forall, names, s, body) => {
            let names: Vec<Obj<'py>> = names.iter().map(|n| text(py, n)).collect();
            let names = PyTuple::new(py, names)?.into_any();
            let q = text(py, if *forall { "forall" } else { "exists" });
            tag(py, "PQuant", vec![q, names, sort(py, s)?, prop(py, body)?])
        }
    }
}

fn annot<'py>(py: Python<'py>, a: &Option<WProp>) -> PyResult<Obj<'py>> {
    match a {
        Some(p) => prop(py, p),
        None => Ok(py.None().into_bound(py)),
    }
}

fn proof<'py>(py: Python<'py>, t: &WProof) -> PyResult<Obj<'py>> {
    match t {
        WProof::Lamda(x, a, b) => tag(py, "Lamda", vec![text(py, x), prop(py, a)?, proof(py, b)?]),
        WProof::Admal(x, a, b) => tag(py, "Admal", vec![text(py, x), prop(py, a)?, proof(py, b)?]),
        WProof::Mu(x, a, c, e) => tag(py, "Mu", vec![text(py, x), prop(py, a)?, proof(py, c)?, proof(py, e)?]),
        WProof::Mutilde(x, a, c, e) => {
            tag(py, "Mutilde", vec![text(py, x), prop(py, a)?, proof(py, c)?, proof(py, e)?])
        }
        WProof::Sonc(e, c) => tag(py, "Sonc", vec![proof(py, e)?, proof(py, c)?]),
        WProof::Cons(c, e) => tag(py, "Cons", vec![proof(py, c)?, proof(py, e)?]),
        WProof::ConsFo(u, e) => tag(py, "ConsFO", vec![term(py, u)?, proof(py, e)?]),
        WProof::Pair(u, c) => tag(py, "TermsPairFO", vec![term(py, u)?, proof(py, c)?]),
        WProof::Destruct(x, s, e) => tag(py, "DestructTermsPairFO", vec![text(py, x), sort(py, s)?, proof(py, e)?]),
        WProof::Goal(n, a) => tag(py, "Goal", vec![text(py, n), annot(py, a)?]),
        WProof::Deleg(n, a) => tag(py, "Deleg", vec![text(py, n), annot(py, a)?]),
        WProof::Laog(n, a) => tag(py, "Laog", vec![text(py, n), annot(py, a)?]),
        WProof::Geled(n, a) => tag(py, "Geled", vec![text(py, n), annot(py, a)?]),
        WProof::Di(n, a) => tag(py, "DI", vec![text(py, n), annot(py, a)?]),
        WProof::Id(n, a) => tag(py, "ID", vec![text(py, n), annot(py, a)?]),
    }
}

/// Reads `text` at a start symbol of the wrapper's grammar (`prop`, `sort`, `foterm`, `term`,
/// `context`) and returns its tree; `ValueError` with the reason when it is not read.
#[pyfunction]
fn parse_wrapper_tree(py: Python<'_>, text: String, start: String) -> PyResult<Py<PyAny>> {
    on_deep_stack(py, move || {
        let read = parse_wrapper(&text, &start);
        Python::attach(|py| -> PyResult<Py<PyAny>> {
            match &read {
                Ok(Wrapper::Prop(p)) => Ok(prop(py, p)?.unbind()),
                Ok(Wrapper::Sort(s)) => Ok(sort(py, s)?.unbind()),
                Ok(Wrapper::Term(t)) => Ok(term(py, t)?.unbind()),
                Ok(Wrapper::Proof(t)) => Ok(proof(py, t)?.unbind()),
                Err(why) => Err(PyValueError::new_err(why.clone())),
            }
        })
    })?
}

/// Checks a certificate without a verdict whose term the caller wrote (the wrapper's direct
/// type check): `(verdict, sites)`, the verdict in a certificate's words (`accepted strict`,
/// `accepted`, `refused CODE at PATH`), the sites as site lines; `ValueError` when the
/// certificate cannot be read (a declaration or the statement refused, a term not read).
#[pyfunction]
fn check_direct(py: Python<'_>, certificate: String) -> PyResult<(String, Vec<String>)> {
    on_deep_stack(py, move || aida_elab::cert::check_direct(&certificate))?.map_err(PyValueError::new_err)
}

/// Checks a certificate as `aida-kernel check` does (a term without `term-origin` is the
/// caller's): the kernel's report when it agrees with the certificate's verdict, sites and sent
/// term; `ValueError` with the disagreement otherwise.
#[pyfunction]
fn check_certificate(py: Python<'_>, certificate: String) -> PyResult<String> {
    on_deep_stack(py, move || aida_elab::cert::check_certificate(&certificate, aida_elab::root::Origin::Caller))?
        .map_err(PyValueError::new_err)
}

#[pymodule]
fn aida_kernel(m: &Bound<'_, PyModule>) -> PyResult<()> {
    m.add_function(wrap_pyfunction!(check_certificate, m)?)?;
    m.add_function(wrap_pyfunction!(parse_wrapper_tree, m)?)?;
    m.add_function(wrap_pyfunction!(check_direct, m)?)?;
    m.add("STACK_BYTES", STACK)?;
    Ok(())
}
