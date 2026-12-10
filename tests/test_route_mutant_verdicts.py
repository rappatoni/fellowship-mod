"""Transport failures in the route sweep do not count as Fellowship refusals."""
from pathlib import Path
from runpy import run_path
from types import SimpleNamespace

from core.dc import typecheck

route_mutants = run_path(str(Path(__file__).resolve().parents[1] / "kernel/tools/route_mutants.py"))


def test_lost_reference_is_unavailable(monkeypatch):
    def replay(*args, **kwargs):
        raise typecheck.TypeCheckFailed("replay failed")

    monkeypatch.setattr(typecheck, "_typecheck_replay", replay)
    prover = SimpleNamespace(lost="the prover session is lost")
    assert route_mutants["run_route"](prover, replay, None, "A", False, None)[0] == "unavailable"
    prover.lost = None
    assert route_mutants["run_route"](prover, replay, None, "A", False, None)[0].startswith("refused ")


def test_historical_and_current_missing_verdicts():
    def row(kind, replay, message=""):
        return {"script": "s", "statement": "A", "kind": kind, "replay": replay,
                "replay_message": message, "direct": "accepted"}

    rows = [row(kind, verdict, message)
            for kind in ("unchanged", "leaf")
            for verdict, message in (("refused Unknown", "Prover I/O EOF: read failed"),
                                     ("refused Unknown", "the prover session is lost: process ended"),
                                     ("unavailable", "replay failed"), ("accepted", ""),
                                     ("refused Unknown", "rejected"))]
    result = route_mutants["summary"](rows)
    assert "5 unchanged terms (1 accepted by both, 1 by one only, 3 without a reference verdict)" in result
    assert "5 changed terms (3 without a reference verdict)" in result
    assert "replay refuses, kernel accepts: 1\n" in result
