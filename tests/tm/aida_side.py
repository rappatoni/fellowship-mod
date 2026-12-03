"""AIDA's side of the Tableau Machine difference tests: the readings of each
pronoun and indefinite of a document.

A pronoun (``?`` choice) or indefinite (``!`` choice) is resolved by a
witness scaffold (core/dc/unfold.py, ``witness_scaffold``): its root is the
choice itself, its alternatives read the argument's body for one candidate
each.  The readings compared are the alternatives whose standing is not OUT,
and, for an indefinite, ``new`` when its own individual (the root) stands.
They are recorded while evaluation computes the standings
(core/comp/standing.py, ``Standing.scaffold``), so they do not depend on
which alternative evaluation then keeps (``--force``) nor on the deferred
answer-selection design (tasks.org, aida-evaluation-answer-selection).

Limits: a witness scaffold the strict phase decides before labelling is not
seen (its alternatives are gone from the term); for two pronouns in one
argument, each one's readings are the union over the other's alternatives
(a projection), so a constraint that excludes only a combination is not
compared.
"""

from __future__ import annotations

import re
import warnings
from contextlib import contextmanager

from core.ac.ast import ConsFO, TermsPairFO
from core.comp import standing as standing_mod

OUT = "OUT"


def _pair_value(node):
    head = None
    if isinstance(node, TermsPairFO):
        head = node.witness
    elif isinstance(node, ConsFO):
        head = node.fo_term
    return getattr(head, "name", None) if head is not None else None


@contextmanager
def _recording(records):
    original = standing_mod.Standing.scaffold

    def spy(self, match, env):
        out = original(self, match, env)
        role, _side, prop, orig, scion, _alt, _kind = match
        if role == "supporter":
            for node, status in ((scion, out[0]), (orig, out[1])):
                value = _pair_value(node)
                if value is not None:
                    records.append((str(prop), value, status,
                                    bool(getattr(node, "instantiated", False))))
        return out

    standing_mod.Standing.scaffold = spy
    try:
        yield
    finally:
        standing_mod.Standing.scaffold = original


def _normal(value, ids):
    """``!a_2`` -> ``!a`` when ``a`` is an indefinite of the document."""
    hit = re.fullmatch(r"([!?])(\w+?)_\d+", value)
    if hit and hit.group(2) in ids:
        return hit.group(1) + hit.group(2)
    return value


def readings(svc, target: str, ids) -> tuple[dict, str]:
    """({choice: set of readings}, the target's class) for the argument
    ``target``; choices are named without their sigil (``he``, ``a``)."""
    records = []
    with _recording(records), warnings.catch_warnings():
        warnings.simplefilter("ignore")
        result = svc.evaluate(svc.target(target))
    roots = {}                                     # prop -> choice
    for prop, value, status, inst in records:
        if not inst and value[:1] in "?!":
            roots.setdefault(prop, (value, status))
    out = {}
    for prop, (choice, status) in roots.items():
        name = choice[1:]
        name = re.sub(r"_\d+$", "", name) if re.sub(r"_\d+$", "", name) in ids else name
        got = out.setdefault(name, set())
        if choice.startswith("!") and status != OUT:
            got.add("new")
    for prop, value, status, inst in records:
        if inst and prop in roots and status != OUT:
            name = roots[prop][0][1:]
            name = re.sub(r"_\d+$", "", name) if re.sub(r"_\d+$", "", name) in ids else name
            out.setdefault(name, set()).add(_normal(value, ids))
    return out, result.nf_class
