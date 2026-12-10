"""Gate G4, reviewer's check: a copy of the module with three functions that go wrong on
purpose, to see what the caller gets.  Applied to a scratch copy only."""
import sys
p = sys.argv[1]
s = open(p).read()
s = s.replace("#[pymodule]", '''
/// The kernel's thread panics (the reviewer's test build only).
#[pyfunction]
fn boom(py: Python<'_>) -> PyResult<u32> {
    on_deep_stack(py, || -> u32 { panic!("deliberate, outside the interpreter") })
}

/// The kernel's thread panics while it holds the interpreter (the reviewer's test build only).
#[pyfunction]
fn boom_attached(py: Python<'_>) -> PyResult<u32> {
    on_deep_stack(py, || -> u32 { Python::attach(|_py| -> u32 { panic!("deliberate, inside the interpreter") }) })
}

#[allow(unconditional_recursion)]
fn down(n: u64) -> u64 {
    let pad = std::hint::black_box([n; 64]);
    down(n + 1) + pad[0]
}

/// The kernel's thread recurses without end (the reviewer's test build only).
#[pyfunction]
fn overflow(py: Python<'_>) -> PyResult<u64> {
    on_deep_stack(py, || down(0))
}

#[pymodule]''')
s = s.replace("    m.add(\"STACK_BYTES\", STACK)?;", '''    m.add_function(wrap_pyfunction!(boom, m)?)?;
    m.add_function(wrap_pyfunction!(boom_attached, m)?)?;
    m.add_function(wrap_pyfunction!(overflow, m)?)?;
    m.add("STACK_BYTES", STACK)?;''')
open(p, "w").write(s)
