"""Fellowship's state and the kernel's after one command (kernel/PLAN.md M7): which fields
differ, and the divergence that explains a difference, when one does (kernel/DIVERGENCES.org).

Used by the shadow backend (``wrap/backends/kernel.py``) and by
``kernel/tools/replay_engine.py``.  Both states are dictionaries read from a machine payload by
``wrap/backends/fellowship.state_from_payload``.  Variables are compared as a set (SPEC Part B,
amendment 10) and declarations as a set (Fellowship lists its denials in an order of its own).
AI-written (Claude Opus 5.5).
"""

import re

FIELDS = ("mode", "current-goal-index", "errors", "warnings", "notes")


def goals_of(state):
    g = state.get("goals") or []
    if g and g[0] == "goal":
        g = [g]
    return [goal_view(x) for x in g]


def _entries(node):
    """[(k v) ...] lists under a goal key: one entry, or a list of entries."""
    if len(node) == 1:
        return []
    rest = node[1:]
    if len(rest) == 1 and rest[0] and isinstance(rest[0][0], list):
        rest = rest[0] if isinstance(rest[0][0][0], list) else rest
    out = []
    for e in rest:
        if e and isinstance(e[0], list):
            out.append(tuple((k, v) for k, v in e))
    return out


def goal_view(g):
    view = {}
    for item in g[1:]:
        if not isinstance(item, list) or not item:
            continue
        key = item[0]
        if key in ("hyps", "ccls"):
            view[key] = tuple(_entries(item))
        elif key == "env":
            view[key] = frozenset(_entries(item))
        else:
            view[key] = item[1] if len(item) > 1 else None
    return view


def compare(fs, ks, *, final=False):
    """Fellowship's state and the kernel's: [(field, fellowship, kernel)]."""
    out = []
    for f in FIELDS:
        a, b = fs.get(f), ks.get(f)
        if f in ("errors", "warnings", "notes"):
            a, b = list(a or []), list(b or [])
        if a != b:
            out.append((f, a, b))
    ga, gb = goals_of(fs), goals_of(ks)
    if ga != gb:
        out.append(("goals", ga, gb))
    if fs.get("proof-term-hash") != ks.get("proof-term-hash"):
        out.append(("proof-term-hash", fs.get("proof-term") if final else fs.get("proof-term-hash"),
                    ks.get("proof-term")))
    return out


def only_d19(diffs):
    """Differences in the goals' marks only (D-19)."""
    if not diffs or any(f != "goals" for f, _, _ in diffs):
        return False
    for f, a, b in diffs:
        if len(a) != len(b):
            return False
        for x, y in zip(a, b):
            if x == y:
                continue
            x2, y2 = dict(x), dict(y)
            if x2.pop("kind") != "delegation" or y2.pop("kind") != "goal" or x2 != y2:
                return False
    return True


def renamed(diffs):
    """The goals differ only in a proposition with a renamed binder (D-16: Fellowship captures;
    D-21: the kernel's new name avoids the quantifier's own names)."""
    for f, a, b in diffs:
        if f != "goals":
            continue
        if len(a) != len(b):
            return False
        for x, y in zip(a, b):
            x2, y2 = dict(x), dict(y)
            pa, pb = x2.pop("active-prop", ""), y2.pop("active-prop", "")
            if x2 != y2 or (pa != pb and not re.search(r"[A-Za-z_]\d+\b", (pa or "") + (pb or ""))):
                return False
    return True


def decided(command, kernel_state):
    """The divergence of a step the kernel refuses by decision, if its error names one."""
    errs = " ".join(kernel_state.get("errors") or [])
    if "cannot be named _" in errs:
        return "D-15"
    if "propositional variable" in errs and "D-20" in errs:
        return "D-20"
    if "outside AIDA's fragment" in errs:
        return "D-09"
    if "not part of AIDA's kernel" in errs:
        return "D-10"
    return None



def decls_of(state):
    decls = state.get("decls")
    if not isinstance(decls, list):
        return None
    return frozenset((d.get("name"), d.get("kind"), d.get("sort") or d.get("prop")) for d in decls)


#: The logic switches, refused while a theorem is open (D-18: the kernel keeps the proof).
_SWITCHES = ("lk", "lj", "minimal", "full")


def several_names_at_focus(before):
    """The focused goal of a state is a quantifier over several names (``forall x,y:N, …``)."""
    if not before:
        return False
    goals = goals_of(before)
    try:
        focus = int(before.get("current-goal-index") or 0)
    except ValueError:
        return False
    if not 1 <= focus <= len(goals):
        return False
    return re.match(r"\(?(forall|exists) [^:,]+,", goals[focus - 1].get("active-prop") or "") is not None


def classify(command, fs, ks, before=None):
    """``(verdict, diffs)``: ``same``; a divergence (``D-19``, ``D-18``, ``D-16/D-21``,
    ``D-15``, ``D-20``, ``D-09``, ``D-10``) that explains every difference; or ``differ``.
    ``before``: Fellowship's state before the command, where it is known.  After any verdict but
    ``same`` and ``D-19`` the two are no longer in step."""
    d = compare(fs, ks)
    da, db = decls_of(fs), decls_of(ks)
    if da is not None and db is not None and da != db:
        d.append(("decls", sorted(da - db), sorted(db - da)))
    if not d:
        return "same", d
    why = decided(command, ks)
    if why is None and only_d19(d):
        return "D-19", d
    word = command.strip().rstrip(".").strip()
    if why is None and word in _SWITCHES and fs.get("mode") == "idle" and ks.get("mode") != "idle":
        return "D-18", d
    if why is None and word.startswith("elim") and {f for f, _, _ in d} <= {"goals", "proof-term-hash"} \
            and (renamed(d) or several_names_at_focus(before)):
        return "D-16/D-21", d
    return why or "differ", d
