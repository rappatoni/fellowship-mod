"""Running a case through the course, GLIF and AIDA, and the differences.

``tm_side`` runs both implementations of the Tableau Machine (with the
overlays) and returns their model sets and the readings of each pronoun and
indefinite; ``aida_side`` builds the AIDA document and returns AIDA's
readings; ``differences`` lists, per pronoun or indefinite, where AIDA's
readings and the tableau's differ.  tests/tm/test_tm.py checks these against
the ledger of known differences (ledger.py).
"""

from __future__ import annotations

import warnings
from dataclasses import dataclass, field
from pathlib import Path

import tmlib
from tmlib import Case, Unsupported


@dataclass
class SystemResult:
    status: str
    models: frozenset = frozenset()
    readings: dict = field(default_factory=dict)
    reason: str = ""


def tm_side(c: Case, cfg: dict, workdir: Path, timeout: float = 20.0) -> dict:
    """{"course": SystemResult, "glif": SystemResult}."""
    _forms, _preds, _consts, refs = tmlib.signature(c)
    out = {}
    for system in ("course", "glif"):
        run = tmlib.run_elpi(system, c, "models", cfg, workdir, timeout)
        ms = tmlib.models_of(run)
        out[system] = SystemResult(run.status, frozenset(ms), tm_readings(c, ms) if refs else {}, run.reason)
    return out


def tm_readings(c: Case, models) -> dict:
    """Readings of each pronoun and indefinite, with a witness named by the
    indefinite that introduced it (``!a``) and ``new`` for an indefinite's
    own fresh witness."""
    _forms, _preds, _consts, refs = tmlib.signature(c)
    kinds = _kinds(c)
    out = {r: set() for r in refs}
    for m in models:
        facts = [lit[3:-1].split() for lit in m if lit.startswith("+(p ref_")]
        introduced = {}                            # witness -> the indefinite that took it first
        for pred, x in facts:
            r = pred[len("ref_"):]
            if kinds.get(r) == "ind" and _is_witness(x):
                introduced.setdefault(x, r)
        for pred, x in facts:
            r = pred[len("ref_"):]
            if r not in out:
                continue
            if _is_witness(x):
                owner = introduced.get(x)
                out[r].add("new" if owner == r else (f"!{owner}" if owner else "new"))
            else:
                out[r].add(x)
    return out


def _is_witness(x: str) -> bool:
    return x.startswith("c") and x[1:].isdigit() or x.startswith("w#")


def _kinds(c: Case) -> dict:
    kinds = {}

    def walk(f):
        if isinstance(f, list):
            if f[0] in ("pron", "ind"):
                kinds[f[1]] = f[0]
            for g in f[1:]:
                walk(g)
    for s in c.sentences:
        walk(tmlib.parse(s))
    return kinds


def aida_side(c: Case) -> dict:
    """{ID: set of readings} from the AIDA document, or {"_error": message}."""
    from aida_side import readings
    from wrap.cli import setup_prover
    from wrap.service import Service

    try:
        doc, owners = tmlib.aida_document(c)
    except Unsupported as e:
        return {"_error": f"unsupported: {e}"}
    kinds = _kinds(c)
    prover = setup_prover()
    try:
        svc = Service.of(prover)
        svc.set_pipeline("unfolded")
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            report = svc.check(doc)
        if not report.ok:
            bad = [(e.text, (e.message or "")[:120]) for e in report.entries if e.status != "ok"]
            return {"_error": f"check failed: {bad[:2]}"}
        out = {}
        for rid, target in owners.items():
            try:
                got, cls = readings(svc, target, set(kinds))
            except Exception as e:                 # noqa: BLE001 - recorded as a difference
                out[rid] = {f"error: {type(e).__name__}"}
                continue
            res = got.get(rid, set())
            if rid not in got and kinds.get(rid) == "ind" and cls == "value":
                res = {"new"}                      # no scaffold: the indefinite's own individual
            out[rid] = res
        return out
    finally:
        prover.close()


def differences(c: Case, tm: dict, aida: dict) -> dict:
    """{ID: (tm readings, AIDA readings)} where they differ; the tableau's
    readings are the course's (the self-test checks GLIF agrees)."""
    if "_error" in aida:
        return {"_document": (frozenset(), frozenset([aida["_error"]]))}
    tmr = tm_readings(c, tm["course"].models)
    out = {}
    for rid in sorted(set(tmr) | set(aida)):
        a, t = frozenset(aida.get(rid, ())), frozenset(tmr.get(rid, ()))
        if a != t:
            out[rid] = (t, a)
    return out
