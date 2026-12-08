"""The kernel backend hands the wrapper the term it holds as a tree (kernel/PLAN.md 4.4,
``proof-term-tree``; plan item 34 c, task aida-kernel-proof-term-tree).  AI-written (Claude Opus
5.5)."""
import pytest

from core.ac.grammar import Grammar
from core.ac.kernel_tree import from_tree, shape
from core.dc import argument
from core.dc.argument import Argument
from wrap.cli import setup_prover
from wrap.interpreter import Interpreter

aida_kernel = pytest.importorskip("aida_kernel")


@pytest.fixture
def kernel_prover(monkeypatch):
    monkeypatch.setenv("ACDC_BACKEND", "kernel")
    prover = setup_prover()
    try:
        yield prover
    finally:
        prover.close()


STEPS = [
    ("declare N : type. declare P : N -> bool. declare c : N.",
     "theorem t : (forall x:N, P[x] -> exists y:N, P[y]).", ["elim x.", "elim h.", "elim [x].", "axiom h."]),
    ("declare A, B : bool. declare ab : (A -> B). declare a : (A).",
     "theorem t : (B).", ["cut (A -> B) h.", "axiom ab.", "elim h.", "axiom a."]),
    ("declare A, B : bool. declare a : (A).", "antitheorem u : (A -> B).", ["elim.", "axiom a."]),
]


@pytest.mark.parametrize("env, statement, steps", STEPS)
def test_every_reply_carries_the_tree_of_the_term_it_printed(kernel_prover, env, statement, steps):
    p = kernel_prover
    for command in env.split(". "):
        p.send_top_level(command.rstrip(".") + ".")
    states = [p.send_command(statement)] + [p.send_command(s) for s in steps[:-1]]
    p.send_command("discard theorem.")
    for state in states:
        text = Argument._normalize_pt_to_unicode(state["proof-term"].strip('"'))
        assert shape(from_tree(state["proof-term-tree"].tuples())) == shape(Grammar().parser.parse(text)), text


def test_an_argument_reads_no_printed_term(kernel_prover, monkeypatch):
    """Recorded arguments, live and replayed, and the derived-connective check before `elim` read
    the engine's tree: the printed term's reader is never called."""
    class NoReading:
        def __init__(self):
            self.parser = self

        def parse(self, text, *a, **k):
            raise AssertionError(f"the printed term was read: {text}")
    monkeypatch.setattr(argument, "Grammar", NoReading)
    for live in (True, False):
        interpreter = Interpreter(kernel_prover, live=live)
        script = ("declare A, B : bool. declare a : (A).\n" if live else "") + (
            f"argument t{int(live)} : (A -> A). elim x. axiom x. dixi.\n"
            f"argument s{int(live)} : (A). axiom a. dixi.\n")
        outcomes = list(interpreter.run(script))
        assert all(o.status in ("ok", "comment") for o in outcomes), [o.message for o in outcomes]
    assert {"t0", "s0", "t1", "s1"} <= set(kernel_prover.arguments)
    state = kernel_prover.send_command("theorem d : ((A -> false) -> A -> false).")
    probe = Argument(kernel_prover, name="d", conclusion="~A -> ~A")
    probe.refuse_elim_on_derived(state, "elim x", ["elim x"])     # reads the tree, refuses nothing
    kernel_prover.send_command("discard theorem.")


def test_the_guard_fails_a_read_of_the_printed_term(kernel_prover, monkeypatch):
    monkeypatch.setattr(argument, "PRINTED_TERM_GUARD", True)
    kernel_prover.send_top_level("declare A : bool.")
    state = kernel_prover.send_command("theorem t : (A -> A).")
    state.pop("proof-term-tree")
    probe = Argument(kernel_prover, name="t", conclusion="A -> A")
    with pytest.raises(AssertionError, match="printed term"):
        probe._state_body(state, Argument._normalize_pt_to_unicode(state["proof-term"].strip('"')))
    kernel_prover.send_command("discard theorem.")


@pytest.mark.fellowship
def test_fellowships_replies_carry_no_tree():
    p = setup_prover()
    try:
        p.send_top_level("declare A : bool.")
        state = p.send_command("theorem t : (A -> A).")
        assert "proof-term" in state and "proof-term-tree" not in state
        p.send_command("discard theorem.")
    finally:
        p.close()
