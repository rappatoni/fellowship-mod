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
//!
//! `Kernel` and `Env` (SPEC E.4, M6): a session's store, and its environments, which never
//! change; a refusal is `KernelError(code, message)`.
//!
//! `Session` (M7): the proof-state engine's command layer (`aida-proofstate`), one per
//! wrapper session; `request(command)` returns the machine payload Fellowship would give.

use std::sync::{Arc, Mutex};

use aida_elab::docenv::{DocEnv, EnvError};
use aida_elab::root::Origin;
use aida_elab::wrapper::{parse_wrapper, WOp, WProof, WProp, WSort, WTerm, Wrapper};
use kernel::{Logic, Store};
use pyo3::create_exception;
use pyo3::exceptions::{PyException, PyRuntimeError, PyValueError};
use pyo3::prelude::*;
use pyo3::types::{PyString, PyTuple};

create_exception!(aida_kernel, KernelError, PyException, "A refusal of the kernel: (code, message), the code of SPEC Part D and Fellowship's wording.");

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

/// The number of nodes of a certificate's term, as the reader reads it, unchecked: what the
/// audit's size bound counts (G7 condition 2); `ValueError` when the certificate is not read.
#[pyfunction]
fn term_size(py: Python<'_>, certificate: String) -> PyResult<usize> {
    on_deep_stack(py, move || aida_elab::cert::term_size(&certificate))?.map_err(PyValueError::new_err)
}

/// Checks a certificate without a verdict whose term the caller wrote (the wrapper's direct
/// type check): `(verdict, sites)`, the verdict in a certificate's words (`accepted strict`,
/// `accepted`, `refused CODE at PATH`), the sites as site lines; `ValueError` when the
/// certificate cannot be read (a declaration or the statement refused, a term not read).
#[pyfunction]
fn check_direct(py: Python<'_>, certificate: String) -> PyResult<(String, Vec<String>)> {
    on_deep_stack(py, move || aida_elab::cert::check_direct(&certificate))?.map_err(PyValueError::new_err)
}

/// The instance of a printed quantifier for a printed witness, as the kernel takes it and as
/// Fellowship takes it (D-16, D-21): `(kernel, fellowship)` printed as Fellowship prints, or
/// `None` when the proposition is not a quantifier; `ValueError` when a text is not read.  For
/// the comparison of the two backends (`wrap/backends/compare.py`).
#[pyfunction]
fn instances(py: Python<'_>, prop: String, witness: String) -> PyResult<Option<(String, String)>> {
    on_deep_stack(py, move || aida_elab::instances::instances(&prop, &witness))?.map_err(PyValueError::new_err)
}

/// Print a certificate term in the wrapper's syntax for independent Fellowship replay.
#[pyfunction]
fn fellowship_term(py: Python<'_>, text: String, refutation: bool) -> PyResult<String> {
    on_deep_stack(py, move || {
        let mut st = Store::new();
        let term = aida_elab::parse_proof_term(&mut st, &text, Some(refutation))
            .map_err(|e| format!("proof term: {e:?}"))?;
        // one quantifier per name, as Fellowship reads it (D-02)
        aida_elab::print::nested(|| aida_elab::print::proof_term(&st, &term, aida_elab::print::Commands::Fellowship))
            .map_err(|e| format!("printing: {e:?}"))
    })?.map_err(PyValueError::new_err)
}

/// The certificate the audit hands to Fellowship (P37 condition 2; aida-elab literal.rs): one
/// quantifier per name, and for an accepted certificate every leaf and annotation literal.
/// `ValueError` with the reason, `aida_elab::literal::UNEXPANDABLE` when a difference in bound
/// names cannot be spelled out.
#[pyfunction]
#[pyo3(signature = (certificate, recorded = false))]
fn fellowship_certificate(py: Python<'_>, certificate: String, recorded: bool) -> PyResult<String> {
    let o = if recorded { Origin::Fellowship } else { Origin::Caller };
    on_deep_stack(py, move || aida_elab::literal::fellowship_certificate(&certificate, o))?.map_err(PyValueError::new_err)
}

/// The audit's tools (kernel/PLAN.md §7; `aida-kernel close|steps|tptp`): the closed
/// certificate; the Fellowship script that builds a certificate's term, ending with `qed.`;
/// the TPTP problem of a (closed) certificate, `axioms_only` without the conjecture.
/// `recorded`: a term without `term-origin` is Fellowship's.  `ValueError` with the reason.
#[pyfunction]
#[pyo3(signature = (certificate, recorded = false))]
fn close_certificate(py: Python<'_>, certificate: String, recorded: bool) -> PyResult<String> {
    let o = if recorded { Origin::Fellowship } else { Origin::Caller };
    on_deep_stack(py, move || aida_elab::close::close_certificate(&certificate, o))?.map_err(PyValueError::new_err)
}

#[pyfunction]
#[pyo3(signature = (certificate, recorded = false))]
fn fellowship_script(py: Python<'_>, certificate: String, recorded: bool) -> PyResult<String> {
    let o = if recorded { Origin::Fellowship } else { Origin::Caller };
    on_deep_stack(py, move || aida_elab::steps::fellowship_script(&certificate, o))?.map_err(PyValueError::new_err)
}

#[pyfunction]
#[pyo3(signature = (certificate, axioms_only = false, recorded = false))]
fn tptp_problem(py: Python<'_>, certificate: String, axioms_only: bool, recorded: bool) -> PyResult<String> {
    let o = if recorded { Origin::Fellowship } else { Origin::Caller };
    on_deep_stack(py, move || aida_elab::tptp::tptp_problem(&certificate, o, axioms_only))?
        .map_err(PyValueError::new_err)
}

/// Checks a certificate as `aida-kernel check` does (a term without `term-origin` is the
/// caller's): the kernel's report when it agrees with the certificate's verdict, sites and sent
/// term; `ValueError` with the disagreement otherwise.
#[pyfunction]
fn check_certificate(py: Python<'_>, certificate: String) -> PyResult<String> {
    on_deep_stack(py, move || aida_elab::cert::check_certificate(&certificate, aida_elab::root::Origin::Caller))?
        .map_err(PyValueError::new_err)
}

type Shared = Arc<Mutex<Store>>;

/// Runs `f` with the session's store on the kernel's thread (`on_deep_stack`).
fn with_store<T: Send + 'static>(
    py: Python<'_>,
    store: &Shared,
    f: impl FnOnce(&mut Store) -> T + Send + 'static,
) -> PyResult<T> {
    let store = store.clone();
    on_deep_stack(py, move || {
        let mut guard = store.lock().map_err(|_| "the kernel's store was left by a thread that ended abnormally")?;
        Ok::<T, &'static str>(f(&mut guard))
    })?
    .map_err(PyRuntimeError::new_err)
}

fn refused(e: EnvError) -> PyErr {
    KernelError::new_err((e.code, e.message))
}

fn origin(word: &str) -> PyResult<Origin> {
    match word {
        "caller" => Ok(Origin::Caller),
        "fellowship" => Ok(Origin::Fellowship),
        _ => Err(PyValueError::new_err(format!("origin is caller or fellowship, not {word}"))),
    }
}

/// One per session: the store in which its environments intern names and propositions.
#[pyclass(frozen, module = "aida_kernel")]
struct Kernel {
    store: Shared,
}

#[pymethods]
impl Kernel {
    #[new]
    fn new() -> Self {
        Kernel { store: Arc::new(Mutex::new(Store::new())) }
    }

    /// The empty environment in a logic (`lk` or `lj`, minimal or full).
    #[pyo3(signature = (logic = "lk", minimal = false))]
    fn env(&self, logic: &str, minimal: bool) -> PyResult<Env> {
        let classical = match logic {
            "lk" => true,
            "lj" => false,
            _ => return Err(PyValueError::new_err(format!("logic is lk or lj, not {logic}"))),
        };
        Ok(Env { store: self.store.clone(), doc: Arc::new(DocEnv::new(Logic { classical, minimal })) })
    }

    /// A new session of the proof-state engine in this kernel's store (Fellowship's start: `lj`,
    /// or a session derived from an existing `Env` without replaying its declarations).
    #[pyo3(signature = (env = None))]
    fn session(&self, py: Python<'_>, env: Option<&Env>) -> PyResult<Session> {
        let made = match env {
            None => with_store(py, &self.store, aida_proofstate::Session::new)?,
            Some(e) => {
                if !Arc::ptr_eq(&self.store, &e.store) {
                    return Err(PyValueError::new_err("the environment belongs to another kernel"));
                }
                let doc = (*e.doc).clone();
                with_store(py, &self.store, move |st| {
                    let window = doc.declarations(st).map(|d| d.is_empty()).unwrap_or(false);
                    aida_proofstate::Session::from_env(st, doc, window)
                })?
            }
        };
        let inner = made.map_err(|e| PyRuntimeError::new_err(format!("{e:?}")))?;
        Ok(Session { store: self.store.clone(), inner: Arc::new(Mutex::new(inner)) })
    }
}

/// The term of a proof state as a reply showed it (`Session.term_tree()`).
#[pyclass(frozen, module = "aida_kernel")]
struct TermTree {
    store: Shared,
    proof: Arc<aida_proofstate::ProofState>,
    thesis: kernel::Name,
}

#[pymethods]
impl TermTree {
    /// The term in its root wrapper (`Mu` or `Mutilde`) as the wrapper's tuple tree, the tree its
    /// grammar reads from the printed term (`aida_elab::tree`); `ValueError` when that grammar
    /// cannot read the term.
    fn tuples(&self, py: Python<'_>) -> PyResult<Py<PyAny>> {
        let (store, held, thesis) = (self.store.clone(), self.proof.clone(), self.thesis);
        on_deep_stack(py, move || {
            let built = match store.lock() {
                Ok(st) => aida_proofstate::Session::tree_of(&st, thesis, &held),
                Err(_) => Err("the kernel's store was left by a thread that ended abnormally".to_owned()),
            };
            Python::attach(|py| -> PyResult<Py<PyAny>> {
                match &built {
                    Ok(t) => Ok(proof(py, t)?.unbind()),
                    Err(why) => Err(PyValueError::new_err(why.clone())),
                }
            })
        })?
    }
}

/// The proof-state engine's command layer: what one Fellowship process holds.
#[pyclass(frozen, module = "aida_kernel")]
struct Session {
    store: Shared,
    inner: Arc<Mutex<aida_proofstate::Session>>,
}

#[pymethods]
impl Session {
    /// One command as Fellowship receives it: the payload `(state ...)` of its reply.
    fn request(&self, py: Python<'_>, text: String) -> PyResult<String> {
        let inner = self.inner.clone();
        with_store(py, &self.store, move |st| {
            inner.lock().map(|mut s| s.request(st, &text)).map_err(|_| "the session was left by a thread that ended abnormally")
        })?
        .map_err(PyRuntimeError::new_err)
    }

    /// A private proof session in the current document environment.
    fn recording(&self, py: Python<'_>) -> PyResult<Session> {
        let inner = self.inner.clone();
        let made = with_store(py, &self.store, move |st| {
            let session = inner.lock().map_err(|_| "session lost".to_owned())?;
            session.recording(st).map_err(|e| format!("{e:?}"))
        })?.map_err(PyRuntimeError::new_err)?;
        Ok(Session { store: self.store.clone(), inner: Arc::new(Mutex::new(made)) })
    }

    /// An independent copy of this session, including any open proof state.
    fn snapshot(&self) -> PyResult<Session> {
        let cloned = self.inner.lock().map_err(|_| PyRuntimeError::new_err("session lost"))?.clone();
        Ok(Session { store: self.store.clone(), inner: Arc::new(Mutex::new(cloned)) })
    }

    /// Submit a private recording's completed proof to this session's normal qed checker.
    fn finish_recording(&self, py: Python<'_>, recording: &Session) -> PyResult<String> {
        if !Arc::ptr_eq(&self.store, &recording.store) {
            return Err(PyValueError::new_err("the recording belongs to another kernel"));
        }
        let source = recording.inner.clone();
        let target = self.inner.clone();
        with_store(py, &self.store, move |st| {
            let proof = source.lock().map_err(|_| "recording lost".to_owned())?
                .proof().cloned().ok_or_else(|| "no recorded proof".to_owned())?;
            target.lock().map_err(|_| "session lost".to_owned())?
                .finish_recording(st, proof).map_err(|e| format!("{e:?}"))
        })?.map_err(PyRuntimeError::new_err)
    }

    /// The term the last reply's payload prints, held for the wrapper as a `TermTree` (PLAN 4.4,
    /// `proof-term-tree`); `None` when the payload prints no proof's term.  Cheap: the tree is
    /// built only when asked for (`TermTree.tuples()`).
    fn term_tree(&self) -> PyResult<Option<TermTree>> {
        let shown = self.inner.lock().map_err(|_| PyRuntimeError::new_err("session lost"))?.shown_proof();
        Ok(shown.map(|(proof, thesis)| TermTree { store: self.store.clone(), proof: Arc::new(proof), thesis }))
    }

    /// The preceding command’s certificate if qed submitted a complete proof to the checker.
    fn certificate(&self, py: Python<'_>) -> PyResult<Option<String>> {
        let inner = self.inner.clone();
        let r = with_store(py, &self.store, move |st| {
            inner.lock().map(|s| s.certificate(st)).map_err(|_| "the session was left by a thread that ended abnormally")
        })?
        .map_err(PyRuntimeError::new_err)?;
        r.map_err(|e| PyRuntimeError::new_err(format!("{e:?}")))
    }

    /// The session's environment now (it never changes afterwards).
    fn env(&self) -> PyResult<Env> {
        let doc = self.inner.lock().map(|s| s.env().clone()).map_err(|_| PyRuntimeError::new_err("session lost"))?;
        Ok(Env { store: self.store.clone(), doc: Arc::new(doc) })
    }

    /// Whether the payload lists the declarations.
    #[getter]
    fn with_decls(&self) -> PyResult<bool> {
        self.inner.lock().map(|s| s.with_decls).map_err(|_| PyRuntimeError::new_err("session lost"))
    }

    #[setter]
    fn set_with_decls(&self, value: bool) -> PyResult<()> {
        self.inner.lock().map(|mut s| s.with_decls = value).map_err(|_| PyRuntimeError::new_err("session lost"))
    }
}

/// An environment of a kernel; it never changes (SPEC E.4).
#[pyclass(frozen, module = "aida_kernel")]
struct Env {
    store: Shared,
    doc: Arc<DocEnv>,
}

impl Env {
    fn next(&self, doc: DocEnv) -> Env {
        Env { store: self.store.clone(), doc: Arc::new(doc) }
    }

    /// Optional wrapper hook. A missing audit, or an audit failure, cannot change a kernel result.
    fn audit(&self, py: Python<'_>, input: (&str, &str, &str), verdict: &str, sites: &[String], source: &str) -> PyResult<()> {
        let audit = py.import("wrap.audit")?;
        if audit.call_method0("enabled")?.is_truthy()? {
            let env = Env { store: self.store.clone(), doc: self.doc.clone() };
            py.import("wrap.audit.kernel")?
                .call_method1("submit_env", (env, input, verdict, sites.to_vec(), source))?;
        }
        Ok(())
    }

}

#[pymethods]
impl Env {
    /// A derived environment in `logic` (`lk` or `lj`) holding only the selected `(name, kind)`
    /// declarations from this environment, without replaying commands.
    #[pyo3(signature = (selected, logic = "lk", minimal = false))]
    fn derive(&self, py: Python<'_>, selected: Vec<(String, String)>, logic: &str, minimal: bool) -> PyResult<Env> {
        let classical = match logic {
            "lk" => true,
            "lj" => false,
            _ => return Err(PyValueError::new_err(format!("logic is lk or lj, not {logic}"))),
        };
        let doc = self.doc.clone();
        let r = with_store(py, &self.store, move |st| doc.derive(st, &selected, Logic { classical, minimal }))?;
        r.map(|d| self.next(d)).map_err(refused)
    }

    /// `declare x1,..,xn : S.`, `declare a : (P).` or `deny d : (P).`: a new environment.
    fn command(&self, py: Python<'_>, text: String) -> PyResult<Env> {
        let doc = self.doc.clone();
        let r = with_store(py, &self.store, move |st| doc.command(st, &text))?;
        r.map(|d| self.next(d)).map_err(refused)
    }

    /// A statement line and a term: `(verdict, sites)` as a certificate words them.
    #[pyo3(signature = (statement, term, origin = "caller"))]
    fn check(&self, py: Python<'_>, statement: String, term: String, origin: &str) -> PyResult<(String, Vec<String>)> {
        let (doc, o) = (self.doc.clone(), self::origin(origin)?);
        let (r, statement, term) = with_store(py, &self.store, move |st| (doc.check(st, &statement, &term, o), statement, term))?;
        let input = (statement.as_str(), term.as_str(), origin);
        match &r {
            Ok((v, sites)) => { let _ = self.audit(py, input, v, sites, "env.check"); }
            Err(e) => { let _ = self.audit(py, input, &format!("refused {}", e.code), &[], "env.check"); }
        }
        r.map_err(refused)
    }

    /// The statement entered as a theorem or denial if its term is accepted strict.
    #[pyo3(signature = (statement, term, origin = "caller"))]
    fn add_theorem(&self, py: Python<'_>, statement: String, term: String, origin: &str) -> PyResult<Env> {
        let (doc, o) = (self.doc.clone(), self::origin(origin)?);
        let (r, statement, term) = with_store(py, &self.store, move |st| (doc.add_theorem(st, &statement, &term, o), statement, term))?;
        let verdict = match &r { Ok(_) => "accepted strict".to_owned(), Err(e) => format!("refused {}", e.code) };
        let _ = self.audit(py, (&statement, &term, origin), &verdict, &[], "env.add_theorem");
        r.map(|d| self.next(d)).map_err(refused)
    }

    /// The environment as a certificate's commands (SPEC E.1), in the order of declaration.
    fn commands(&self, py: Python<'_>) -> PyResult<Vec<String>> {
        let doc = self.doc.clone();
        with_store(py, &self.store, move |st| doc.commands(st))?.map_err(refused)
    }

    /// `[(name, kind, text)]` in the order of declaration, from the `start`-th on; kind `sort`,
    /// `prop` or `moxia`.
    #[pyo3(signature = (start = 0))]
    fn declarations(&self, py: Python<'_>, start: usize) -> PyResult<Vec<(String, String, String)>> {
        let doc = self.doc.clone();
        let r = with_store(py, &self.store, move |st| doc.declarations_from(st, start))?.map_err(refused)?;
        Ok(r.into_iter().map(|(n, k, t)| (n, k.to_owned(), t)).collect())
    }

    #[getter]
    fn logic(&self) -> &'static str {
        if self.doc.logic().classical {
            "lk"
        } else {
            "lj"
        }
    }

    #[getter]
    fn minimal(&self) -> bool {
        self.doc.logic().minimal
    }
}

#[pymodule]
fn aida_kernel(m: &Bound<'_, PyModule>) -> PyResult<()> {
    m.add_class::<Kernel>()?;
    m.add_class::<Env>()?;
    m.add_class::<Session>()?;
    m.add_class::<TermTree>()?;
    m.add("KernelError", m.py().get_type::<KernelError>())?;
    m.add_function(wrap_pyfunction!(check_certificate, m)?)?;
    m.add_function(wrap_pyfunction!(parse_wrapper_tree, m)?)?;
    m.add_function(wrap_pyfunction!(check_direct, m)?)?;
    m.add_function(wrap_pyfunction!(term_size, m)?)?;
    m.add_function(wrap_pyfunction!(instances, m)?)?;
    m.add_function(wrap_pyfunction!(close_certificate, m)?)?;
    m.add_function(wrap_pyfunction!(fellowship_script, m)?)?;
    m.add_function(wrap_pyfunction!(fellowship_certificate, m)?)?;
    m.add_function(wrap_pyfunction!(fellowship_term, m)?)?;
    m.add_function(wrap_pyfunction!(tptp_problem, m)?)?;
    m.add("STACK_BYTES", STACK)?;
    Ok(())
}
