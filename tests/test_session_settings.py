"""Backend, parser and type-check route are settings of a session (kernel/PLAN.md 4.4, plan item
34 d, task aida-kernel-session-settings): sessions with different settings run side by side in one
process, the environment variables only give the defaults.  AI-written (Claude Opus 5.5)."""
import pytest

from core.ac import syntax
from core.ac.kernel_tree import shape
from core.dc import typecheck
from wrap.backends.fellowship import FellowshipBackend
from wrap.cli import session_settings, setup_prover
from wrap.interpreter import Interpreter
from wrap.service import Service

pytest.importorskip("aida_kernel")

SCRIPT = ("declare A, B : bool. declare a : (A). declare ab : (A -> B).\n"
          "argument s : (B). cut (A -> B) h. axiom ab. elim h. axiom a. dixi.\n")


def outcomes(session, text):
    return [(o.status, o.message) for o in Interpreter(session).run(text)]


@pytest.mark.fellowship
def test_a_fellowship_and_a_kernel_session_side_by_side(monkeypatch):
    from wrap.backends.kernel import KernelBackend
    monkeypatch.setenv("ACDC_BACKEND", "shadow")       # the default, which neither session takes
    fellowship = setup_prover(backend="fellowship")
    kernel = setup_prover(backend="kernel")
    try:
        assert isinstance(fellowship.backend, FellowshipBackend)
        assert isinstance(kernel.backend, KernelBackend)
        assert (fellowship.backend_mode, kernel.backend_mode) == ("fellowship", "kernel")
        # interleaved, command by command
        for line in SCRIPT.splitlines(keepends=True):
            assert outcomes(fellowship, line) == outcomes(kernel, line)
        assert set(fellowship.declarations) == set(kernel.declarations)
        assert shape(fellowship.arguments["s"].body) == shape(kernel.arguments["s"].body)
        assert fellowship.doc.env is None and kernel.doc.env is not None   # who keeps the environment
        # a debate session takes its parent's settings
        child = kernel.spawn_child()
        try:
            assert isinstance(child.backend, KernelBackend) and child.backend_mode == "kernel"
        finally:
            child.close()
        assert session_settings(kernel)["backend"] == "kernel"
    finally:
        fellowship.close()
        kernel.close()


def test_the_parser_is_the_sessions(monkeypatch):
    monkeypatch.setenv("ACDC_BACKEND", "kernel")
    monkeypatch.setenv("ACDC_PARSER", "lark")
    read = []
    original = syntax._parse_kernel
    monkeypatch.setattr(syntax, "_parse_kernel", lambda text, start: read.append(text) or original(text, start))
    lark, kernel = setup_prover(), setup_prover(parser="kernel")
    try:
        assert (lark.parser_route, kernel.parser_route) == ("lark", "kernel")
        term = 'μa:A.<a1||a>'
        for session in (lark, kernel):
            for c in ("declare A : bool.", "declare a1 : (A)."):
                Service.of(session).command(c)
        Service.of(lark).register("r", "A", term)
        assert read == []
        Service.of(kernel).register("r", "A", term)
        assert read, "the kernel session's text was not read by the kernel's reader"
        assert syntax.ROUTE.get() is None                       # nothing left in force outside
    finally:
        lark.close()
        kernel.close()


def test_the_typecheck_route_is_the_sessions(monkeypatch):
    monkeypatch.setenv("ACDC_BACKEND", "kernel")
    monkeypatch.setenv("ACDC_TYPECHECK_ROUTE", "replay")
    routes = []
    for name in ("replay", "direct"):
        original = getattr(typecheck, f"_typecheck_{name}")
        monkeypatch.setattr(typecheck, f"_typecheck_{name}",
                            lambda *a, _n=name, _o=original, **k: routes.append(_n) or _o(*a, **k))
    replay, direct = setup_prover(), setup_prover(typecheck_route="direct")
    try:
        assert (replay.typecheck_route, direct.typecheck_route) == ("replay", "direct")
        for session, expected in ((replay, "replay"), (direct, "direct")):
            routes.clear()
            term = syntax.parse_proof_term("μa:A.<a1||a>")
            for c in ("declare A : bool.", "declare a1 : (A)."):
                Service.of(session).command(c)
            typecheck.typecheck(session, term, "t", "A", False)
            assert routes == [expected]
    finally:
        replay.close()
        direct.close()


def test_an_unknown_setting_is_refused():
    with pytest.raises(ValueError, match="ACDC_BACKEND must be one of"):
        setup_prover(backend="coq")
