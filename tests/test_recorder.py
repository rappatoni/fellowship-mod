"""The golden-corpus recorder (wrap/backends/record.py; kernel/PLAN.md, 6.1):
with ACDC_RECORD set, a backend writes every proof attempt - environment,
statement, steps with their states, how it ended - and every refused
top-level command; without it, nothing."""
import json

import pytest

from wrap.backends.fellowship import FellowshipBackend
from wrap.backends.record import note_sent_term, recorder_from_env
from wrap.cli import setup_prover
from wrap.prover import ProverError


def _records(directory):
    lines = [line for f in sorted((directory / "raw").glob("*.jsonl"))
             for line in f.read_text(encoding="utf-8").splitlines() if line]
    return [json.loads(line) for line in lines]


def test_off_by_default(monkeypatch):
    monkeypatch.delenv("ACDC_RECORD", raising=False)
    assert recorder_from_env() is None


def test_attempts_their_environment_and_refusals_are_recorded(tmp_path, monkeypatch):
    monkeypatch.setenv("ACDC_RECORD", str(tmp_path))
    p = setup_prover()
    try:
        assert isinstance(p.backend, FellowshipBackend) and p.backend.recorder is not None
        p.send_top_level("declare A, B : bool.")
        with pytest.raises(ProverError, match="not declared"):
            p.send_top_level("declare x : (Nowhere).")
        p.send_command("theorem t : (A -> A).")
        p.send_command("elim a.")
        with pytest.raises(ProverError):
            p.send_command("axiom b.")                 # refused: no such hypothesis
        p.send_command("axiom a.")
        p.send_command("qed.")
        p.send_command("antitheorem u : (B).")
        p.send_command("discard theorem.")
    finally:
        p.close()
    records = _records(tmp_path)
    attempts = [r for r in records if r["type"] == "attempt"]
    assert [a["statement"] for a in attempts] == ["theorem t : (A -> A).", "antitheorem u : (B)."]
    proved, discarded = attempts
    assert proved["logic"] == {"lj": False, "minimal": False}          # setup_prover: lk
    assert proved["env"] == ["declare A, B : bool."]
    assert [s["command"] for s in proved["steps"]] == ["elim a.", "axiom b.", "axiom a.", "qed."]
    assert proved["steps"][1]["state"]["errors"]                      # the refusal is kept
    assert proved["end"] == "qed" and proved["final"]["proof-term"]
    assert proved["side"] == "proof" and discarded["side"] == "refutation"
    # a proved theorem is part of every later environment
    assert discarded["env"] == ["declare A, B : bool.", "declare t : (A -> A)."]
    assert discarded["end"] == "discard"
    assert discarded["final"]["goals"]           # the open site, not the state after the discard
    refused = [r["command"] for r in records if r["type"] == "toplevel"]
    assert "declare x : (Nowhere)." in refused


def test_a_term_the_wrapper_sends_goes_with_the_next_attempt(tmp_path, monkeypatch):
    from core.ac.syntax import parse_proof_term
    monkeypatch.setenv("ACDC_RECORD", str(tmp_path))
    p = setup_prover()
    try:
        p.send_top_level("declare A : bool.")
        term = parse_proof_term("\\a:A.a")
        note_sent_term(p, term, "register")
        p.send_command("theorem t : (A -> A).")
        p.send_command("discard theorem.")
    finally:
        p.close()
    (attempt,) = [r for r in _records(tmp_path) if r["type"] == "attempt"]
    assert attempt["sent"]["kind"] == "register"
    assert "a" in attempt["sent"]["term"]
