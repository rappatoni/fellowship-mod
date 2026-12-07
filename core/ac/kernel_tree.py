"""The kernel's trees as the wrapper's objects, and the shadow comparison (kernel/PLAN.md 4.3,
4.4; M5).  AI-written (Claude Opus 5.5).

The Python module ``aida_kernel`` (``make kernel``) hands trees back as nested tuples tagged
with the names of the classes in ``core/ac/prop.py`` and ``core/ac/ast.py``; ``from_tree``
builds the objects, in one pass and without recursion (a deep tree must not exhaust Python's
stack).  Binder, leaf and site annotations become text exactly as the Lark transformer
(``core/ac/syntax.py``) makes them: the proposition's ``str``.

``ACDC_PARSER=shadow`` runs Lark and the kernel on every text and returns Lark's answer; a
difference is a *mismatch*: written to ``kernel/shadow-mismatches.jsonl`` (or
``ACDC_SHADOW_LOG``) and kept in ``MISMATCHES``, which ``tests/conftest.py`` turns into a
failure of the test that caused it.  What is compared (``shape``): the class of every node
and every field, names and annotation texts included, exactly; for a text both refuse,
nothing (their messages differ by design).
"""

from __future__ import annotations

import atexit
import dataclasses
import enum
import json
import os
from pathlib import Path

from core.ac import ast as A
from core.ac.prop import (
    BinOp, PApp, PBin, PCoNeg, PFalse, PNeg, PQuant, PSym, PTrue, Quantifier,
    SArr, SProp, SSet, SSym, TApp, TSym,
)

#: The mismatches of the current test (``tests/conftest.py`` reads and clears it).
MISMATCHES: list = []

#: Comparisons made in this process, by kind; written to ``ACDC_SHADOW_STATS`` at exit.
COMPARED: dict = {}


def _write_stats() -> None:
    path = os.environ.get("ACDC_SHADOW_STATS")
    if path and COMPARED:
        try:
            with open(path, "a", encoding="utf-8") as out:
                out.write(json.dumps({"pid": os.getpid(), **COMPARED}) + "\n")
        except OSError:
            pass


atexit.register(_write_stats)

_ROOT = Path(__file__).resolve().parents[2]


class KernelSyntaxError(ValueError):
    """The kernel did not read the text; the message is the kernel's."""


def _text(prop):
    return None if prop is None else str(prop)


#: For each tag: the positions of the tuple that are trees, and how the object is built from
#: the tuple with those positions already converted.
_NODES = {
    "PTrue": ((), lambda v: PTrue()),
    "PFalse": ((), lambda v: PFalse()),
    "PSym": ((), lambda v: PSym(v[1])),
    "PApp": ((1, 2), lambda v: PApp(v[1], v[2])),
    "PNeg": ((1,), lambda v: PNeg(v[1])),
    "PCoNeg": ((1,), lambda v: PCoNeg(v[1])),
    "PBin": ((1, 3), lambda v: PBin(v[1], BinOp.IMP if v[2] == "->" else BinOp.MINUS, v[3])),
    "PQuant": ((3, 4), lambda v: PQuant(Quantifier.FORALL if v[1] == "forall" else Quantifier.EXISTS,
                                        tuple(v[2]), v[3], v[4])),
    "SSet": ((), lambda v: SSet()),
    "SProp": ((), lambda v: SProp()),
    "SSym": ((), lambda v: SSym(v[1])),
    "SArr": ((1, 2), lambda v: SArr(v[1], v[2])),
    "TSym": ((), lambda v: TSym(v[1])),
    "TApp": ((1, 2), lambda v: TApp(v[1], v[2])),
    "Lamda": ((2, 3), lambda v: A.Lamda(A.Hyp(A.DI(v[1]), str(v[2])), v[3])),
    "Admal": ((2, 3), lambda v: A.Admal(A.Pyh(A.ID(v[1]), str(v[2])), v[3])),
    "Mu": ((2, 3, 4), lambda v: A.Mu(A.ID(v[1]), str(v[2]), v[3], v[4])),
    "Mutilde": ((2, 3, 4), lambda v: A.Mutilde(A.DI(v[1]), str(v[2]), v[3], v[4])),
    "Sonc": ((1, 2), lambda v: A.Sonc(v[1], v[2])),
    "Cons": ((1, 2), lambda v: A.Cons(v[1], v[2])),
    "ConsFO": ((1, 2), lambda v: A.ConsFO(v[1], v[2])),
    "TermsPairFO": ((1, 2), lambda v: A.TermsPairFO(v[1], v[2])),
    "DestructTermsPairFO": ((2, 3), lambda v: A.DestructTermsPairFO(v[1], v[2], v[3])),
    "Goal": ((2,), lambda v: A.Goal(v[1], _text(v[2]))),
    "Deleg": ((2,), lambda v: A.Deleg(v[1], _text(v[2]))),
    "Laog": ((2,), lambda v: A.Laog(v[1], _text(v[2]))),
    "Geled": ((2,), lambda v: A.Geled(v[1], _text(v[2]))),
    "DI": ((2,), lambda v: A.DI(v[1], _text(v[2]))),
    "ID": ((2,), lambda v: A.ID(v[1], _text(v[2]))),
}


def from_tree(tree):
    """The object of a tagged tuple tree (children first, no recursion)."""
    values: list = []
    stack = [(tree, False)]
    while stack:
        node, ready = stack.pop()
        if node is None:
            values.append(None)
            continue
        kids, build = _NODES[node[0]]
        if not ready:
            stack.append((node, True))
            stack.extend((node[i], False) for i in reversed(kids))
            continue
        v = list(node)
        if kids:
            done = values[-len(kids):]
            del values[-len(kids):]
            for i, value in zip(kids, done):
                v[i] = value
        values.append(build(v))
    return values[0]


def parse(text: str, start: str):
    """``text`` read by the kernel at a start symbol of the wrapper's grammar."""
    import aida_kernel

    try:
        tree = aida_kernel.parse_wrapper_tree(text, start)
    except ValueError as error:
        raise KernelSyntaxError(str(error)) from None
    return from_tree(tree)


# -- the shadow comparison ------------------------------------------------------------------

def shape(x):
    """Everything about an object that the comparison looks at: classes and fields, exactly."""
    if x is None or isinstance(x, (str, int, bool)):
        return x
    if isinstance(x, enum.Enum):
        return (type(x).__name__, x.value)
    if isinstance(x, (tuple, list)):
        return tuple(shape(i) for i in x)
    if dataclasses.is_dataclass(x):
        return (type(x).__name__,) + tuple((f.name, shape(getattr(x, f.name))) for f in dataclasses.fields(x))
    if hasattr(x, "__dict__"):
        return (type(x).__name__,) + tuple((k, shape(v)) for k, v in sorted(vars(x).items()))
    return (type(x).__name__, repr(x))


def count(kind: str, outcome: str) -> None:
    """One comparison of ``kind`` with ``outcome`` (``both read``, ``both refuse``, …)."""
    key = f"{kind}: {outcome}"
    COMPARED[key] = COMPARED.get(key, 0) + 1


def record_mismatch(kind: str, **details) -> None:
    """Log a difference between the reference route and the kernel's."""
    entry = {"kind": kind, "test": os.environ.get("PYTEST_CURRENT_TEST"), **details}
    MISMATCHES.append(entry)
    path = Path(os.environ.get("ACDC_SHADOW_LOG") or _ROOT / "kernel" / "shadow-mismatches.jsonl")
    try:
        with path.open("a", encoding="utf-8") as log:
            log.write(json.dumps(entry, default=repr) + "\n")
    except OSError:
        pass
