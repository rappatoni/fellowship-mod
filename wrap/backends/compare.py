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


#: The kernel's warning on a binder that takes a theorem's or denial's name (D-04, D-17, decided
#: by the author 2026-12-09: kept, with a warning); Fellowship gives none, and nothing else differs.
_NAME_WARNING = re.compile(r"^The (hypothesis|conclusion|variable) \S+ takes the name of the (theorem|denial) ")


def _messages(state, field, kernel):
    out = list(state.get(field) or [])
    if kernel and field == "warnings":
        out = [w for w in out if not _NAME_WARNING.match(w)]
    return out


def _canon(prop):
    """A proposition as the comparison takes it: up to the names of bound variables (D-01) and
    the merging of quantifiers in print (D-02), as the wrapper's canonical form has it."""
    if not isinstance(prop, str):
        return prop
    try:
        from core.dc.debate_graph import canonical_prop
        return canonical_prop(prop)
    except Exception:
        return prop


def _canon_goal(view):
    out = dict(view)
    if "active-prop" in out:
        out["active-prop"] = _canon(out["active-prop"])
    for key in ("hyps", "ccls"):
        if key in out:
            out[key] = tuple(tuple((k, _canon(v) if k == "prop" else v) for k, v in e) for e in out[key])
    return out


def compare(fs, ks, *, final=False):
    """Fellowship's state and the kernel's: [(field, fellowship, kernel)]."""
    out = []
    for f in FIELDS:
        a, b = fs.get(f), ks.get(f)
        if f in ("errors", "warnings", "notes"):
            a, b = _messages(fs, f, False), _messages(ks, f, True)
        if a != b:
            out.append((f, a, b))
    ga, gb = goals_of(fs), goals_of(ks)
    if [_canon_goal(g) for g in ga] != [_canon_goal(g) for g in gb]:
        out.append(("goals", ga, gb))
    if fs.get("proof-term-hash") != ks.get("proof-term-hash") \
            and not _same_but_merged(fs.get("proof-term-hash"), ks.get("proof-term"), fs.get("proof-term")):
        out.append(("proof-term-hash", fs.get("proof-term") if final else fs.get("proof-term-hash"),
                    ks.get("proof-term")))
    return out


def unmerged(text: str) -> str:
    """A printed term or proposition with every quantifier over several names written as nested
    quantifiers, as Fellowship prints what was written nested (D-02: the kernel prints
    consecutive quantifiers of one kind and sort as one)."""
    out, i, n = [], 0, len(text)
    head = re.compile(r"(forall|exists) ((?:[A-Za-z0-9_']+,)+[A-Za-z0-9_']+):")
    while i < n:
        m = head.match(text, i)
        if m is None or (i > 0 and (text[i - 1].isalnum() or text[i - 1] == "_")):
            out.append(text[i]); i += 1
            continue
        j, depth = m.end(), 0          # the sort runs to the first ',' outside parentheses
        while j < n and not (text[j] == "," and depth == 0):
            depth += {"(": 1, ")": -1}.get(text[j], 0)
            j += 1
        sort = text[m.end():j]
        out.append("".join(f"{m.group(1)} {name}:{sort}," for name in m.group(2).split(",")))
        i = j + 1
    return "".join(out)


def _same_but_merged(fellowship_hash, kernel_term, fellowship_term=None) -> bool:
    """D-02: the two terms are the same written with one quantifier per name.  With Fellowship's
    term (whose hash must be its own), both are written so; Fellowship keeps a quantifier over
    several names as written, the kernel merges consecutive ones in print, so `forall x,x:N,
    forall x,y:N` is `forall x,x,x,y:N` for it (P37 review, finding 3).  Without it, the kernel's
    term so written must have Fellowship's hash."""
    if not fellowship_hash or not isinstance(kernel_term, str) or "," not in kernel_term:
        return False
    import hashlib
    nested = unmerged(kernel_term)
    if isinstance(fellowship_term, str) and hashlib.md5(fellowship_term.encode()).hexdigest() == fellowship_hash:
        return nested == unmerged(fellowship_term)
    return nested != kernel_term and hashlib.md5(nested.encode()).hexdigest() == fellowship_hash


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
            x, y = _canon_goal(x), _canon_goal(y)
            if x == y:
                continue
            x2, y2 = dict(x), dict(y)
            if x2.pop("kind") != "delegation" or y2.pop("kind") != "goal" or x2 != y2:
                return False
    return True


def decided(command, kernel_state):
    """The divergence of a step the kernel refuses by decision, if its error names one (a
    command at the top level is refused in a note)."""
    errs = " ".join((kernel_state.get("errors") or []) + (kernel_state.get("notes") or []))
    if "cannot be named _" in errs:
        return "D-15"
    if "propositional variable" in errs and "D-20" in errs:
        return "D-20"
    if "outside AIDA's fragment" in errs:
        return "D-09"
    if "not part of AIDA's kernel" in errs:
        return "D-10"
    # plan item 37 (decided by the author 2026-12-09)
    if "closes a proof goal, and this is a refutation goal" in errs \
            or "closes a refutation goal, and this is a proof goal" in errs:
        return "D-11"
    word = command.strip().split(" ")[0].rstrip(".")
    if "is already defined" in errs and word in ("qed", "declare", "deny"):
        return "D-08"
    if "is not a sort: only a name declared of type type" in errs:
        return "D-05"
    if "_ cannot be declared" in errs:
        return "D-06"
    return None



def decls_of(state):
    decls = state.get("decls")
    if not isinstance(decls, list):
        return None
    # a declared proposition up to bound names and the merging of quantifiers (D-01, D-02)
    return frozenset((d.get("name"), d.get("kind"), d.get("sort") or _canon(d.get("prop"))) for d in decls)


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


_LEAF_STEP = re.compile(r"^\s*(?P<step>axiom|moxia)(?:\s+(?P<name>[^\s.]+))?\s*\.\s*$")
_DECLARATION = re.compile(r"^\s*(?P<verb>declare|deny)\s+(?P<name>[^\s:,]+)\s*:\s*\((?P<prop>.*)\)\s*\.\s*$", re.S)
_STATEMENT = re.compile(r"^\s*(?P<verb>theorem|antitheorem)\s+(?P<name>[^\s:]+)\s*:\s*(?:\[[^\]]*\]\s*)?"
                        r"\((?P<prop>.*)\)\s*\.\s*$", re.S)


def registered(command, fs, known, pending):
    """Keep ``known`` (``{name: (kind, proposition)}``, kind ``theorem`` or ``denial``) up to date
    after ``command``, accepted by Fellowship; ``pending`` holds the statement being proved.
    Returns the new ``pending``."""
    if fs.get("errors"):
        return pending
    m = _DECLARATION.match(command)
    if m:
        known[m["name"]] = ("denial" if m["verb"] == "deny" else "theorem", m["prop"])
        return pending
    m = _STATEMENT.match(command)
    if m:
        return (m["name"], "denial" if m["verb"] == "antitheorem" else "theorem", m["prop"])
    if command.strip().rstrip(".").strip() == "qed" and pending is not None:
        known[pending[0]] = pending[1:]
        return None
    return pending


def predicted_bound_names(command, fs, ks, before, known=None):
    """D-01 by prediction (P37 review, condition 3): ``axiom`` or ``moxia`` at Fellowship's focused
    goal before it, refused by Fellowship as not trivial and closed by the kernel, where what the
    step names (a hypothesis, else a theorem; a conclusion, else a denial; without a name, any of
    them) states the goal's proposition up to bound names by the wrapper's canonical form."""
    m = _LEAF_STEP.match(command)
    if m is None or ks.get("errors") or not any("not trivial" in e for e in fs.get("errors") or []):
        return False
    goal = focused_goal(before) if before else None
    if goal is None or not goal.get("active-prop"):
        return False
    local_key, kind = ("hyps", "theorem") if m["step"] == "axiom" else ("ccls", "denial")
    local = [dict(e) for e in goal.get(local_key) or ()]
    local = [(e.get("name"), e.get("prop")) for e in local]
    registered_ = [(n, p) for n, (k, p) in (known or {}).items() if k == kind]
    for d in (before.get("decls") or []) if isinstance(before.get("decls"), list) else []:
        if d.get("prop"):
            registered_.append((d.get("name"), d.get("prop")))
    name = m["name"]
    if name is not None:
        candidates = [p for n, p in local if n == name] or [p for n, p in registered_ if n == name]
    else:
        candidates = [p for _, p in local + registered_]
    target = _canon(goal["active-prop"])
    return any(isinstance(p, str) and _canon(p) == target for p in candidates)


def _quantifier_heads(prop):
    """``[(head, rest)]`` for each quantifier at the top of a proposition written nested."""
    out, text = [], unmerged(prop.strip())
    head = re.compile(r"(forall|exists) [A-Za-z0-9_']+:")
    while True:
        m = head.match(text)
        if m is None:
            return out
        j, depth = m.end(), 0
        while j < len(text) and not (text[j] == "," and depth == 0):
            depth += {"(": 1, ")": -1}.get(text[j], 0)
            j += 1
        out.append((text[:j + 1], text[j + 1:]))
        text = text[j + 1:]


def predicted_several_names(command, fs, ks, before, d):
    """D-02 by prediction (P37 review, condition 3): ``elim.`` at a focused goal whose quantifier
    Fellowship holds over several names: Fellowship's new goal is the body with every name taken,
    the kernel's the quantifier over the names after the first (one name per quantifier), both by
    the wrapper's canonical form; nothing else differs but the goals and the term.  Where a name
    is repeated, Fellowship refuses the step and keeps its goal."""
    if command.strip().rstrip(".").strip() != "elim" or not before:
        return False
    goal = focused_goal(before)
    prop = (goal or {}).get("active-prop") or ""
    m = re.match(r"^(forall|exists) ((?:[A-Za-z0-9_']+,)+[A-Za-z0-9_']+):", prop)
    if m is None:
        return False
    fields = {f for f, _, _ in d}
    # a name repeated in the quantifier: Fellowship refuses to take both, the goal unchanged
    repeated = len(set(m.group(2).split(","))) < len(m.group(2).split(",")) \
        and any("already defined" in e for e in fs.get("errors") or []) and not ks.get("errors")
    if not fields <= ({"goals", "proof-term-hash"} | ({"mode", "errors"} if repeated else set())):
        return False
    names = len(m.group(2).split(","))
    heads = _quantifier_heads(prop)
    if len(heads) < names:
        return False
    kernel_expected, fellowship_expected = heads[0][1], (prop if repeated else heads[names - 1][1])
    fg, kg = focused_goal(fs), focused_goal(ks)
    if fg is None or kg is None:
        return False
    return _canon(fg.get("active-prop")) == _canon(fellowship_expected) \
        and _canon(kg.get("active-prop")) == _canon(kernel_expected)



def classify(command, fs, ks, before=None, instances=None, known=None):
    """``(verdict, diffs)``: ``same``; a divergence (``D-19``, ``D-18``, ``D-16/D-21``,
    ``D-15``, ``D-20``, ``D-09``, ``D-10``; since plan item 37 ``D-11``, ``D-08``, ``D-05``,
    ``D-06``, ``D-01``, ``D-02``) that explains every difference; or ``differ``.  The kernel's
    warnings of D-04 and D-17 are left out, and goals are compared up to bound names and the
    merging of quantifiers (D-01, D-02).
    ``before``: Fellowship's last full state before the command; ``instances``:
    ``aida_kernel.instances`` (D-16/D-21 is predicted only with both); ``known``: the theorems and
    denials registered so far, ``{name: (kind, proposition)}`` (``Comparison`` keeps them)."""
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
    # D-01 and D-02 by prediction (P37 review, condition 3), as D-16 above
    if why is None and predicted_bound_names(command, fs, ks, before, known):
        return "D-01", d
    if why is None and predicted_several_names(command, fs, ks, before, d):
        return "D-02", d
    return why or "differ", d


#: The verdicts after which the two are no longer in step: the comparison waits for the next
#: ``discard all`` (D-18 is brought back in step instead).
OUT_OF_STEP = ("D-16/D-21", "D-15", "D-20", "D-09", "D-10", "D-11", "D-08", "D-05", "D-06", "D-01", "D-02",
               "differ")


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
        self.known, self.pending = {}, None
        #: the kernel's full state just before a step in quiet mode (``ShadowBackend`` asks for it)
        self.kernel_before = None

    def reset(self):
        self.before, self.abandoned, self.in_step = None, None, True
        self.known, self.pending = {}, None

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
        before = self.before
        if "goals" not in fs and self.kernel_before is not None:
            before = self.kernel_before         # a quiet reply: Fellowship's last full state is older
        self.kernel_before = None
        verdict, d = classify(command, theirs, ks, before, self.instances, self.known)
        self.pending = registered(command, fs, self.known, self.pending)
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
