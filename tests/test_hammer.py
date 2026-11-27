"""The hammer hook (tasks.org, aida-tweety-hammer-hook): a hammer
constructs arguments from the declarations and AIDA registers them and
their debates.  A stub hammer stands in for tweety-aida."""
import json
import warnings
from pathlib import Path
from types import SimpleNamespace

import jsonschema
import pytest

from wrap.cli import setup_prover
from wrap.serialize import to_json
from wrap.service import InvalidRequest, NotFound, Service
from wrap.syntax import SyntaxRefused, parse

SCHEMA = json.loads(Path("wrap/schemas/aida.schema.json").read_text())

DOC = """lk.
declare Bird, Flies, Penguin : bool.
declare bird : (Bird).
declare penguins : (Penguin -> Flies -> false).
"""


def stub(seen):
    def hammer(declarations, presumables, issue):
        seen.append((declarations, presumables, issue))
        if issue == "Nothing":
            raise ValueError("the issue Nothing is not a declared atom or its negation")
        return SimpleNamespace(
            registrations=[
                ("h_fly", "Flies", "μh_fly:Flies.<μb:Flies.<!1:(Bird -> Flies)||bird*b>||h_fly>"),
                ("h_nofly", "Flies", "μ'h_nofly:Flies.<h_nofly||μ'y:Flies.<penguins||!1:Penguin*y*_F_>>"),
                ("h_bad", "Flies", "μh_bad:Flies.<nosuch||h_bad>"),
            ],
            debates=[("h_d1", "pro", "Flies", [("h_fly", None, None, None), ("h_nofly", "attack", "h_fly", "rebut")]),
                     ("h_d2", "pro", "Flies", [("h_bad", None, None, None)])],
            notes=["a declaration left out"],
            text="register h_fly : Flies := \"...\".\n")
    return hammer


@pytest.fixture
def svc(monkeypatch):
    seen = []
    monkeypatch.setattr("wrap.hammers.load_hammer", lambda reasoner: stub(seen))
    p = setup_prover()
    s = Service.of(p)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        s.check(DOC)
    s.seen = seen
    yield s
    p.close()


def test_parse_hammer():
    c = parse("hammer Flies with aspic presuming Bird -> Flies, Penguin")
    assert c.kind == "hammer" and c["issue"] == "Flies" and c["reasoner"] == "aspic"
    assert c["presumables"] == ["Bird -> Flies", "Penguin"]
    assert parse("hammer ~Flies with aspic")["presumables"] == []
    for bad in ("hammer Flies", "hammer with aspic", "hammer Flies with aspic assuming A"):
        with pytest.raises(SyntaxRefused):
            parse(bad)


def test_hammer_registers_arguments_and_debates(svc):
    report = svc.hammer("Flies", "aspic", ["Bird -> Flies", "Penguin"])
    declarations, presumables, issue = svc.seen[0]
    assert declarations["bird"] == ("prop", "Bird") and declarations["Flies"][0] == "sort"
    assert presumables == ["Bird -> Flies", "Penguin"] and issue == "Flies"
    assert report.arguments == ["h_fly", "h_nofly"]          # h_bad refused, noted
    assert report.debates == ["h_d1"]                          # h_d2 dropped: its opening was refused
    assert any("h_bad not registered" in n for n in report.notes)
    assert any("h_d2 dropped" in n for n in report.notes)
    assert "a declaration left out" in report.notes
    assert svc.session.recording_debate is None and "h_d2" not in svc.session.debates
    assert svc.evaluate("h_d1", mode="skeptical", semantics="grounded").nf_class in ("value", "open")
    out = to_json(report)
    jsonschema.validate(out, SCHEMA)
    assert out["kind"] == "hammer" and out["arguments"] == ["h_fly", "h_nofly"]


def test_hammer_refusals(svc, monkeypatch):
    with pytest.raises(InvalidRequest, match="not a declared atom"):
        svc.hammer("Nothing", "aspic")
    from wrap.hammers import HammerNotFound

    def missing(reasoner):
        raise HammerNotFound(reasoner)
    monkeypatch.setattr("wrap.hammers.load_hammer", missing)
    with pytest.raises(NotFound, match="no hammer for reasoner 'delp'"):
        svc.hammer("Flies", "delp")


def test_hammer_command(svc):
    report = svc.check(DOC + "hammer Flies with aspic presuming Bird -> Flies.\n")
    o = report.entries[-1]
    assert o.kind == "hammer" and o.status == "ok"
    assert "2 argument(s) and 1 debate(s)" in o.message
