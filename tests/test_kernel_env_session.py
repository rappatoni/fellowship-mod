"""The document's environment in the kernel (kernel/PLAN.md M6; ``wrap/kernel_env.py``):
under ACDC_BACKEND=shadow the kernel's environment equals Fellowship's declarations after
every command that changes it; under ACDC_BACKEND=kernel the document's declarations are
derived from it and equal Fellowship's.  Skipped where the module is not built (``make
kernel``).  AI-written (Claude Opus 5.5)."""

import warnings

import pytest

pytest.importorskip("aida_kernel")

from wrap import kernel_env  # noqa: E402

# the tests compare the backends: they choose theirs and may start Fellowship
pytestmark = pytest.mark.fellowship

DOCUMENT = [
    "lk.",
    "declare N : type.",
    "declare P : N -> bool.",
    "declare A, B : bool.",
    "declare c : N.",
    "declare ax : (A -> B).",
    "deny d : (B).",
    "declare pc : (P[c]).",
    "argument a : (A -> B).", "axiom ax.", "qed.",
    "theorem t : (A -> A).", "prove t.", "elim x.", "axiom x.", "qed.",
]


def run(lines, backend, monkeypatch):
    from wrap.cli import setup_prover
    from wrap.interpreter import Interpreter
    monkeypatch.setenv("ACDC_BACKEND", backend)
    prover = setup_prover()
    interpreter = Interpreter(prover)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        for line in lines:
            for outcome in interpreter.run(line):
                assert outcome.status in ("ok", "comment"), (line, outcome.message)
    return prover


def view(declarations):
    return {name: (getattr(d, "kind", "prop"), str(d)) for name, d in declarations.items()}


def test_fellowship_keeps_no_kernel_environment(monkeypatch):
    prover = run(DOCUMENT[:4], "fellowship", monkeypatch)
    try:
        assert prover.doc.env is None
    finally:
        prover.close()


def test_shadow_the_kernels_environment_is_fellowships(monkeypatch):
    from core.ac import kernel_tree
    before = len(kernel_tree.MISMATCHES)
    prover = run(DOCUMENT, "shadow", monkeypatch)
    try:
        env = set(prover.doc.env.declarations())
        assert env == kernel_env.fellowship_declarations(prover, prover.last_state)
        names = {n for n, _, _ in env}
        assert {"N", "P", "A", "B", "c", "ax", "d", "pc", "a", "t"} <= names
        assert ("d", "moxia", "B") in env and ("t", "prop", "A->A") in env
        assert len(kernel_tree.MISMATCHES) == before and not prover.doc.env_diverged
    finally:
        prover.close()


def test_kernel_the_documents_declarations_are_derived_and_equal_fellowships(monkeypatch):
    reference = run(DOCUMENT, "fellowship", monkeypatch)
    derived = run(DOCUMENT, "kernel", monkeypatch)
    try:
        assert view(derived.declarations) == view(reference.declarations)
    finally:
        reference.close()
        derived.close()


def test_the_logic_of_the_environment_is_the_documents(monkeypatch):
    prover = run(["lj.", "declare A : bool."], "shadow", monkeypatch)
    try:
        assert (prover.doc.env.logic, prover.doc.env.minimal) == ("lj", False)
        assert prover.doc.env.declarations() == [("A", "sort", "bool")]
    finally:
        prover.close()


def test_a_difference_is_recorded_once(monkeypatch, tmp_path):
    from core.ac import kernel_tree
    # the planted difference goes to a log of its own, not to the run's mismatch log
    monkeypatch.setenv("ACDC_SHADOW_LOG", str(tmp_path / "planted.jsonl"))
    prover = run(DOCUMENT[:3], "shadow", monkeypatch)
    before, counts = len(kernel_tree.MISMATCHES), dict(kernel_tree.COMPARED)
    try:
        # plant a difference: the kernel's environment loses a declaration
        prover.doc.env = kernel_env.kernel_of(prover).env("lk", False).command("declare N : type.")
        for line in ("declare A : bool.", "declare B : bool."):
            prover.send_top_level(line)
        recorded = kernel_tree.MISMATCHES[before:]
        assert len(recorded) == 1 and recorded[0]["kind"] == "environment"
        assert (tmp_path / "planted.jsonl").read_text().count("\n") == 1
        assert prover.doc.env_diverged
    finally:
        del kernel_tree.MISMATCHES[before:]
        kernel_tree.COMPARED.clear()
        kernel_tree.COMPARED.update(counts)     # the planted comparison is not one of the run's
        prover.close()
