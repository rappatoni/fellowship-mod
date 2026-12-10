"""The golden-corpus recorder (wrap/backends/record.py; kernel/PLAN.md, 6.1):
with ACDC_RECORD set, a backend writes every proof attempt - environment,
statement, steps with their states, how it ended - and every refused
top-level command; without it, nothing."""
import json

import pytest

from wrap.backends.fellowship import FellowshipBackend

pytestmark = pytest.mark.fellowship   # the recorder watches Fellowship's replies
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


def test_each_raw_file_names_the_binary_first(tmp_path, monkeypatch):
    monkeypatch.setenv("ACDC_RECORD", str(tmp_path))
    p = setup_prover()
    try:
        p.send_top_level("declare A : bool.")
        p.send_command("theorem t : (A -> A).")
        p.send_command("discard theorem.")
    finally:
        p.close()
    for f in (tmp_path / "raw").glob("*.jsonl"):
        meta = json.loads(f.read_text(encoding="utf-8").splitlines()[0])
        assert meta["type"] == "meta" and len(meta["sha256"]) == 64 and meta["fsp"]


def test_a_command_that_ends_fellowship_is_the_attempts_last_step(tmp_path, monkeypatch):
    # core.ml:334: instantiating a predicate variable aborts Fellowship (DIVERGENCES, D-07)
    monkeypatch.setenv("ACDC_RECORD", str(tmp_path))
    p = setup_prover()
    try:
        p.send_top_level("declare A : bool.")
        p.send_command("antitheorem u : (forall x:bool, x).")
        with pytest.raises(ProverError):
            p.send_command("elim [A].")
    finally:
        p.close()
    (attempt,) = [r for r in _records(tmp_path) if r["type"] == "attempt"]
    assert attempt["end"] == "process-ended"
    assert attempt["steps"][-1]["command"] == "elim [A]."
    assert attempt["steps"][-1]["state"]["lost"]


def test_refused_logic_switches_and_discard_all_are_recorded(tmp_path, monkeypatch):
    # instructions.ml:115-125 and :323-329: notes, the state unchanged
    monkeypatch.setenv("ACDC_RECORD", str(tmp_path))
    backend = FellowshipBackend(str(__import__("pathlib").Path(__file__).resolve().parents[1]
                                    / "wrap" / "fellowship" / "fsp"),
                                dict(__import__("os").environ, FSP_MACHINE="1"))
    try:
        for command in ("lk.", "declare A : bool.", "lj.", "lk A.", "discard all A.", "declare."):
            backend.state_of(backend.request(command), command_for_error=command)
        backend.state_of(backend.request("theorem t : (A -> A)."), command_for_error="theorem")
        backend.state_of(backend.request("discard theorem."), command_for_error="discard")
    finally:
        backend.close()
    records = _records(tmp_path)
    refused = [r["command"] for r in records if r["type"] == "toplevel"]
    assert refused == ["lj.", "lk A.", "discard all A.", "declare."]
    (attempt,) = [r for r in records if r["type"] == "attempt"]
    assert attempt["env"] == ["declare A : bool."]      # the refused discard all kept it
    assert attempt["logic"] == {"lj": False, "minimal": False}


def test_a_logic_switch_inside_a_proof_ends_the_attempt(tmp_path, monkeypatch):
    # instructions.ml:120 answers with the idle state: Fellowship abandons the proof (D-18)
    monkeypatch.setenv("ACDC_RECORD", str(tmp_path))
    backend = FellowshipBackend(str(__import__("pathlib").Path(__file__).resolve().parents[1]
                                    / "wrap" / "fellowship" / "fsp"),
                                dict(__import__("os").environ, FSP_MACHINE="1"))
    try:
        for command in ("lk.", "declare A, B : bool.", "theorem t : (A -> B -> A).", "elim x.", "lj.",
                        "theorem u : (A -> A).", "elim z.", "axiom z.", "qed."):
            backend.state_of(backend.request(command), command_for_error=command)
    finally:
        backend.close()
    first, second = [r for r in _records(tmp_path) if r["type"] == "attempt"]
    assert [s["command"] for s in first["steps"]] == ["elim x.", "lj."] and first["end"] == "abandoned"
    assert second["statement"] == "theorem u : (A -> A)." and second["end"] == "qed"
