"""The two ADF solvers audit each other (tasks.org aida-labeller-cross-audit).

AI-written (Claude Opus 5.5), 2026-12-08.  adf-bdd and BAss are both
untrusted (aida-bass-stable).  ``install()`` puts a hook into the labeller
(``core.comp.adf_label.LABELLED_HOOKS``) that submits each labelling to
the background audit as the kind ``labeller``: the exported ADF with its
statements renamed s1..sn, the semantics, the solver that answered, and its
models.  The check recomputes them with the other solver:

- stable from BAss: adf-bdd ``naive --stm``; stable from the fallback: BAss
- grounded (adf-bdd): the statement-wise meet of BAss's complete
  labellings, which is the grounded one (it is complete and below every
  complete labelling)
- complete (adf-bdd): BAss ``--complete``
- preferred (adf-bdd, the maximal complete ones): BAss ``--preferred``

and compares the model sets exactly.  A tool that is missing, times out or
fails makes the outcome inconclusive.  The public body (what may go to a
public issue) is the anonymised ADF, the commands, both model sets and the
versions; the map back to the statements stays in the local report.
"""

import json
import re
from pathlib import Path

KIND = "labeller"
DEFAULT_RATE = 20

_installed = False


def install() -> None:
    """Hook the labeller into the audit, once per process."""
    global _installed
    if _installed:
        return
    from core.comp import adf_label
    adf_label.LABELLED_HOOKS.append(_hook)
    _installed = True


def _models_text(interpretations, name_map):
    mark = {True: "T", False: "F", None: "u"}
    return sorted(" ".join(f"{mark[v[s]]}({name_map[s]})" for s in name_map) for v in interpretations)


def _hook(adf, semantics, solver, interpretations):
    from wrap import audit
    if not audit.enabled():
        return
    from core.comp.oracle import diamond_export
    text, name_map = diamond_export(adf)
    key = f"{semantics}\n{text}"
    if not audit.selected(KIND, key):
        return
    audit.submit(KIND, {"semantics": semantics, "solver": solver, "adf": text,
                        "models": _models_text(interpretations, name_map),
                        "names": {atom: original.replace("\x01", "[") + "]"
                                  for original, atom in name_map.items()}}, key)


# -- the check --------------------------------------------------------------

_TOKEN = re.compile(r"([TFu])\((\w+)\)")
_VALUE = {"T": True, "F": False, "u": None}


def _parse_formula(s):
    from core.comp.oracle import const, var, neg, conj, disj
    s = s.replace(" ", "")
    pos = 0

    def expr():
        nonlocal pos
        m = re.compile(r"(and|or|neg|c)\(").match(s, pos)
        if m:
            op = m.group(1)
            pos = m.end()
            if op == "c":
                value = s[pos]
                pos += 2
                return const(value == "v")
            args = [expr()]
            while s[pos] == ",":
                pos += 1
                args.append(expr())
            pos += 1
            return neg(args[0]) if op == "neg" else (conj if op == "and" else disj)(*args)
        m = re.compile(r"\w+").match(s, pos)
        pos = m.end()
        return var(m.group(0))
    return expr()


def _read_adf(text):
    """The ADF of a DIAMOND text as written by ``diamond_export``."""
    from core.comp.oracle import ADF
    statements, ac = [], {}
    for line in text.splitlines():
        line = line.strip()
        if line.startswith("s("):
            statements.append(line[2:-2])
        elif line.startswith("ac("):
            name, formula = line[3:-2].split(",", 1)
            ac[name] = _parse_formula(formula)
    return ADF(statements, ac, guard=False)


def _as_set(interpretations):
    return {frozenset(v.items()) for v in interpretations}


def _from_text(models):
    return {frozenset((atom, _VALUE[mark]) for mark, atom in _TOKEN.findall(line)) for line in models}


def _to_text(models):
    mark = {True: "T", False: "F", None: "u"}
    return sorted(" ".join(f"{mark[val]}({atom})" for atom, val in sorted(m, key=lambda x: int(x[0][1:])))
                  for m in models)


def _meet(interpretations):
    if not interpretations:
        return []
    out = {}
    for s in interpretations[0]:
        values = {v[s] for v in interpretations}
        out[s] = values.pop() if len(values) == 1 else None
    return [out]


def _versions():
    from core.comp.oracle import find_adf_bdd, find_bass
    import subprocess
    versions = {}
    adf_bdd = find_adf_bdd()
    if adf_bdd:
        try:
            versions["adf-bdd"] = subprocess.run([adf_bdd, "--version"], capture_output=True,
                                                 text=True, timeout=10).stdout.strip()
        except (OSError, subprocess.TimeoutExpired):
            versions["adf-bdd"] = "unknown"
    bass = find_bass()
    if bass:
        stamp = Path(bass).parent.parent / "bass.rev"
        versions["BAss"] = stamp.read_text().strip() if stamp.exists() else f"unknown ({bass})"
    return versions


def recompute(adf, semantics, solver, timeout):
    """(other solver, how, interpretations) for the other solver's answer."""
    from core.comp.oracle import run_adf_bdd, run_bass
    if semantics == "stable" and solver == "BAss":
        return "adf-bdd", "adf-bdd -q --lx --lib naive --stm", run_adf_bdd(adf, "stable", timeout=timeout)
    if semantics == "stable":
        return "BAss", "BAss --stable", run_bass(adf, "stable", timeout=timeout)
    if semantics == "grounded":
        return ("BAss", "BAss --complete, the statement-wise meet",
                _meet(run_bass(adf, "complete", timeout=timeout)))
    return "BAss", f"BAss --{semantics}", run_bass(adf, semantics, timeout=timeout)


def check(payload, timeout):
    from core.comp.oracle import SolverNotFound, SolverTimeout, SolverFailed
    from wrap.audit.checks import Outcome
    semantics, solver = payload["semantics"], payload["solver"]
    adf = _read_adf(payload["adf"])
    ours = _from_text(payload["models"])
    versions = _versions()
    try:
        other, how, theirs_list = recompute(adf, semantics, solver, timeout)
    except (SolverNotFound, SolverTimeout, SolverFailed) as e:
        return Outcome("inconclusive", f"{semantics}: the re-check could not run: {e}",
                       details={"semantics": semantics, "solver": solver, "versions": versions})
    theirs = _as_set(theirs_list)
    details = {"semantics": semantics, "solver": solver, "other": other,
               "statements": len(adf.statements), "models": len(ours), "versions": versions}
    if ours == theirs:
        return Outcome("agree", f"{semantics}: {solver} and {other} agree on {len(ours)} model(s) "
                                f"of {len(adf.statements)} statement(s)", details=details)
    only_ours, only_theirs = _to_text(ours - theirs), _to_text(theirs - ours)
    body = "\n".join([
        f"**{semantics} labellings: {solver} and {other} disagree** on an ADF of "
        f"{len(adf.statements)} statements (renamed s1..sn; no debate text).",
        "", f"- answered by {solver}: {len(ours)} model(s)",
        f"- re-checked by {other} ({how}): {len(theirs)} model(s)",
        f"- versions: {json.dumps(versions)}",
        "", "Models only " + solver + " gave:", "```", *only_ours, "```",
        "", "Models only " + other + " gave:", "```", *only_theirs, "```",
        "", "The ADF (DIAMOND format):", "```", payload["adf"].rstrip(), "```"])
    files = {"adf.adf": payload["adf"],
             f"models-{solver}.txt": "\n".join(_to_text(ours)) + "\n",
             f"models-{other}.txt": "\n".join(_to_text(theirs)) + "\n",
             "names.json": json.dumps(payload.get("names", {}), indent=1)}
    return Outcome("diverge", f"{semantics}: {solver} gave {len(ours)} model(s), {other} "
                              f"{len(theirs)}, on {len(adf.statements)} statement(s)",
                   details=dict(details, only_ours=len(only_ours), only_theirs=len(only_theirs)),
                   files=files, public_body=body)


def _register():
    from wrap.audit.checks import register
    register(KIND, check, rate=DEFAULT_RATE)          # ACDC_AUDIT_RATE_LABELLER overrides


_register()
