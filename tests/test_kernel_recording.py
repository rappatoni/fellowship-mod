"""A recording owns its proof until the document checks and registers it."""
import pytest

from wrap.backends.kernel import KernelBackend
from wrap.cli import setup_prover
from wrap.interpreter import Interpreter


@pytest.fixture
def kernel_prover(monkeypatch):
    pytest.importorskip("aida_kernel")
    monkeypatch.setenv("ACDC_BACKEND", "kernel")
    prover = setup_prover()
    try:
        yield prover
    finally:
        prover.close()


@pytest.mark.parametrize("live", [False, True])
def test_dixi_uses_recorded_proof(kernel_prover, monkeypatch, live):
    prover = kernel_prover
    commands = []
    original = KernelBackend.request

    def counted(self, command, **kwargs):
        commands.append(command)
        return original(self, command, **kwargs)

    monkeypatch.setattr(KernelBackend, "request", counted)
    interpreter = Interpreter(prover, live=live)
    assert all(o.status == "ok" for o in interpreter.run(
        "declare A : bool. argument a : (A -> A). elim x. axiom x."))
    assert commands.count("elim x.") == commands.count("axiom x.") == 1
    assert "a" not in prover.declarations
    prover.send_top_level("declare B : bool.")
    commands.clear()
    [done] = interpreter.run("dixi.")
    assert done.status == "ok", done.message
    assert commands == []
    assert prover.arguments["a"].citable
    assert {"a", "B"} <= prover.declarations.keys()
    certificate = prover.backend.session.certificate()
    assert "declare B : bool." in certificate and "verdict accepted strict" in certificate


@pytest.mark.parametrize("live", [False, True])
def test_abandon_drops_open_proof(kernel_prover, monkeypatch, live):
    interpreter = Interpreter(kernel_prover, live=live)
    assert all(o.status == "ok" for o in interpreter.run("declare A : bool. argument a : (A)."))

    def unexpected(self, command, **kwargs):
        pytest.fail(f"abandon sent {command}")

    with monkeypatch.context() as patch:
        patch.setattr(KernelBackend, "request", unexpected)
        [dropped] = interpreter.run("discard theorem.")
    assert dropped.status == "ok" and "a" not in kernel_prover.names
    assert all(o.status == "ok" for o in interpreter.run("argument a : (A). by default. dixi."))
    assert "a" in kernel_prover.arguments and "a" not in kernel_prover.declarations


def test_live_retry_after_refused_derived_tactic(kernel_prover):
    interpreter = Interpreter(kernel_prover, live=True)
    assert all(o.status == "ok" for o in interpreter.run("declare A : bool. argument a : (~A)."))
    [bad] = interpreter.run("tactic neg _.")
    assert bad.status == "refused"
    [retried, default, done] = interpreter.run("tactic neg h. by default. dixi.")
    assert retried.status == "ok" and default.status == "ok" and done.status == "ok", done.message
    assert kernel_prover.arguments["a"].instructions == ["tactic neg h", "by default"]


def test_live_retry_after_refused_step_with_cited_site(kernel_prover):
    interpreter = Interpreter(kernel_prover, live=True)
    assert all(o.status == "ok" for o in interpreter.run(
        "declare A, B : bool.\n"
        "argument helper : (A).\nby default.\ndixi.\n"
        "argument a : (A -> B).\nelim x.\ncut (A) h.\ncite helper.\nprev.\n"
    ))
    [bad] = interpreter.run("axiom missing.")
    assert bad.status == "refused"
    [step, done] = interpreter.run("by default. dixi.")
    assert step.status == "ok" and done.status == "ok", done.message
    arg = kernel_prover.arguments["a"]
    assert any(name == "helper" and not strict for _, name, strict, _ in arg.citations)
    assert arg.delegations


@pytest.mark.parametrize("live", [False, True])
def test_refine_with_referents_and_citations(kernel_prover, live):
    interpreter = Interpreter(kernel_prover, live=live)
    assert all(o.status == "ok" for o in interpreter.run(
        "declare N : type.\n"
        "declare P : N -> bool.\n"
        "declare c : N.\n"
        "argument helper : (P[c]).\nby default.\ndixi.\n"
        "argument a : [?x:N] (P[c] -> P[?x]).\n"
        "elim h.\n"
        "cut (P[c]) k.\n"
        "cite helper.\n"
        "dixi.\n"
    ))
    assert all(o.status == "ok" for o in interpreter.run("prove a.\nby default.\ndixi.\n"))
    arg = kernel_prover.arguments["a"]
    assert arg.referent_env == [("?x", "N")]
    assert any(name == "helper" and not strict for _, name, strict, _ in arg.citations)
    assert arg.delegations


def test_script_rejection_timing_and_final_next(kernel_prover, caplog):
    interpreter = Interpreter(kernel_prover, live=False)
    assert all(o.status == "ok" for o in interpreter.run("declare A, B : bool."))

    bad_step = list(interpreter.run("argument a : (A -> B).\naxiom missing.\ndixi.\n"))
    assert [o.status for o in bad_step] == ["ok", "ok", "refused"]
    assert "missing" in bad_step[-1].message
    assert "a" not in kernel_prover.names

    bad_syntax = list(interpreter.run("argument b : (A /\\ B).\nelim x.\ndixi.\n"))
    assert [o.status for o in bad_syntax] == ["ok", "ok", "refused"]
    assert "conjunction" in bad_syntax[-1].message
    assert "b" not in kernel_prover.names

    with caplog.at_level("WARNING"):
        next_tail = list(interpreter.run("argument c : (A -> A).\nelim x.\nnext.\ndixi.\n"))
    assert [o.status for o in next_tail] == ["ok", "ok", "ok", "ok"]
    assert any("final 'next'" in r.message for r in caplog.records)

    reopened_tail = list(interpreter.run("prove c.\ndixi.\n"))
    assert [o.status for o in reopened_tail] == ["ok", "ok"]

    reopened_fail = list(interpreter.run("prove c.\naxiom x.\ndixi.\n"))
    assert [o.status for o in reopened_fail] == ["ok", "ok", "refused"]


def test_isolation_when_parent_changes_during_recording(kernel_prover):
    interpreter = Interpreter(kernel_prover, live=False)
    assert all(o.status == "ok" for o in interpreter.run(
        "declare A : bool.\nargument a : (A -> A).\nelim x.\naxiom x.\n"
    ))
    kernel_prover.send_top_level("declare x : bool.")
    [refused] = interpreter.run("qed.")
    assert refused.status == "refused"
    assert "a" not in kernel_prover.names and "x" in kernel_prover.declarations

    assert all(o.status == "ok" for o in interpreter.run("argument b : (~A).\nby default.\n"))
    [strict_refused] = interpreter.run("qed.")
    assert strict_refused.status == "refused"
    assert "b" not in kernel_prover.doc.written and "b" not in kernel_prover.declarations

    assert all(o.status == "ok" for o in interpreter.run("argument c : (A -> A).\nelim y.\n"))
    kernel_prover.new_document()
    [replaced] = interpreter.run("dixi.")
    assert replaced.status == "refused"
    assert "replaced" in replaced.message
    assert "c" not in kernel_prover.names

