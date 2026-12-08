"""Fellowship's state and the kernel's after one command (kernel/PLAN.md M7): which fields
differ, and the divergence that explains a difference, when one does (kernel/DIVERGENCES.org).

Used by the shadow backend (``wrap/backends/kernel.py``), ``kernel/tools/replay_engine.py`` and
``kernel/tools/random_steps.py``, through ``Comparison``, which keeps what a comparison of one
command needs from the ones before: Fellowship's last full state (for the prediction of D-16 and
D-21) and the goals of a proof Fellowship abandoned at a logic switch (D-18).  Both states are dictionaries read from a machine payload by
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


def same_but_marks(x, y):
    """Two goals that are the same, or differ only as D-19 says (a delegation in Fellowship's
    payload, an obligation in the kernel's)."""
    if x == y:
        return True
    x2, y2 = dict(x), dict(y)
    return x2.pop("kind", None) == "delegation" and y2.pop("kind", None) == "goal" and x2 == y2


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
_INSTANCE_STEP = re.compile(r"^\s*elim\s+(?:\[(?P<term>[^\]]*)\]|(?P<name>[^\s\[\].]+))\s*\.\s*$")


def focused_goal(state):
    goals = goals_of(state)
    try:
        focus = int(state.get("current-goal-index") or 0)
    except ValueError:
        return None
    return goals[focus - 1] if 1 <= focus <= len(goals) else None


def predicted_instance(command, fs, ks, before, instances):
    """D-16 / D-21 by an exact prediction (G5 review, condition 3): ``command`` instantiates a
    quantifier (``elim [u].`` or ``elim x.``) at Fellowship's focused goal before it, and the
    two states differ only in the one goal that replaces it, whose proposition is in the kernel
    the instance SPEC A.3 gives and in Fellowship the one D-16 or D-21 describes
    (``aida_kernel.instances``); the term's hash differs with it."""
    m = _INSTANCE_STEP.match(command)
    goal = focused_goal(before) if before else None
    if m is None or goal is None:
        return False
    witness = m.group("term") if m.group("term") is not None else m.group("name")
    try:
        found = instances(goal.get("active-prop") or "", witness.strip())
    except ValueError:
        return False
    if found is None or found[0] == found[1]:
        return False
    kernel_prop, fellowship_prop = found
    for f in FIELDS:
        if list(fs.get(f) or []) != list(ks.get(f) or []) if f in ("errors", "warnings", "notes") \
                else fs.get(f) != ks.get(f):
            return False
    ga, gb = goals_of(fs), goals_of(ks)
    if len(ga) != len(gb):
        return False
    new = f"{goal.get('meta')}.1"
    differing = [(x, y) for x, y in zip(ga, gb) if not same_but_marks(x, y)]
    if len(differing) != 1:
        return False
    x, y = differing[0]
    x2, y2 = dict(x), dict(y)
    if x2.pop("active-prop") != fellowship_prop or y2.pop("active-prop") != kernel_prop:
        return False
    return same_but_marks(x2, y2) and x.get("meta") == new


def classify(command, fs, ks, before=None, instances=None):
    """``(verdict, diffs)``: ``same``; a divergence (``D-19``, ``D-18``, ``D-16/D-21``,
    ``D-15``, ``D-20``, ``D-09``, ``D-10``) that explains every difference; or ``differ``.
    ``before``: Fellowship's last full state before the command; ``instances``:
    ``aida_kernel.instances`` (D-16/D-21 is predicted only with both)."""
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
    if why is None and instances is not None and {f for f, _, _ in d} <= {"goals", "proof-term-hash"} \
            and predicted_instance(command, fs, ks, before, instances):
        return "D-16/D-21", d
    return why or "differ", d


#: The verdicts after which the two are no longer in step: the comparison waits for the next
#: ``discard all`` (D-18 is brought back in step instead).
OUT_OF_STEP = ("D-16/D-21", "D-15", "D-20", "D-09", "D-10", "differ")


class Comparison:
    """The comparison of one Fellowship and one kernel session, command by command.

    ``send_kernel(command)`` sends a command to the kernel's session alone.  After D-18 (a logic
    switch refused while a theorem is open: Fellowship abandons the proof, the kernel keeps it)
    the kernel's proof is dropped with ``discard theorem.`` as Fellowship's was (and the switch is
sent again, refused alike, so that both hold the too-late note as their last messages), and until the
    next theorem opens Fellowship's payload must keep showing the abandoned goals while the
    kernel shows none (both idle, the same term, focus and messages).  ``in_step`` is False
    after a verdict of ``OUT_OF_STEP`` until ``discard all``."""

    def __init__(self, send_kernel=None, instances=None):
        self.send_kernel = send_kernel
        self.instances = instances
        self.before = None
        self.abandoned = None
        self.in_step = True

    def reset(self):
        self.before, self.abandoned, self.in_step = None, None, True

    def step(self, command, fs, ks):
        word = command.strip().rstrip(".").strip()
        if word == "discard all":
            self.reset()
        if not self.in_step:
            return "skipped", []
        theirs = fs
        if self.abandoned is not None:
            if fs.get("mode") != "idle":
                self.abandoned = None            # a new theorem: Fellowship shows its goals
            elif "goals" in fs and goals_of(fs) == self.abandoned and not goals_of(ks):
                theirs = dict(fs)
                theirs.pop("goals", None)        # the abandoned goals Fellowship keeps showing
                ks = dict(ks)
                ks.pop("goals", None)
        verdict, d = classify(command, theirs, ks, self.before, self.instances)
        if verdict == "D-18" and self.send_kernel is not None:
            # the kernel's proof dropped as Fellowship's was, then the refused switch again, so
            # that the kernel's last messages are the too-late note, as Fellowship's are
            self.send_kernel("discard theorem.")
            self.send_kernel(command)
            self.abandoned = goals_of(fs)
        elif verdict in OUT_OF_STEP:
            self.in_step = False
        if "goals" in fs:                        # a full state (not a quiet one)
            self.before = fs
        return verdict, d
