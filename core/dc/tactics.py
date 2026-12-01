"""The wrapper's own tactics: ``tactic NAME [ARGS].`` inside an argument.

Each derived connective (core/ac/derived.py) comes with its tactic, the only
rule that decomposes it where the user wrote it: ``tactic neg`` for
negation, ``tactic coneg`` for co-negation (see ``_coneg``) (tasks.org,
aida-derived-negation; aida-tactic-registration for the design question it
answers in part).  A tactic is *elaborated* into Fellowship commands: it
drives the prover step by step, reading the goals after each, so the proof
term holds only Fellowship's own constructors.  The argument records the
call (``tactic neg``), and a replay elaborates it again.

``tactic neg`` - negation, ``~A := A -> false``:

- proving ``~A`` (the focused goal on the right): ``λy:A.μz:false.<y||e>``,
  leaving the refutation ``e`` of ``A`` as the goal: ``elim y. cut (A) z.
  axiom y.``.  ``tactic neg h.`` names the hypothesis ``h``; without a name
  it gets the one Fellowship's own negation rule gave it.
- refuting ``~A`` (the focused goal on the left): ``t*_F_``, leaving the
  proof ``t`` of ``A`` as the goal: ``elim.``, then the falsum it leaves is
  closed with its eliminator (``next. idtac. elim.``) and the focus goes
  back.  Either way the goals are left in the order, and with the focus,
  that Fellowship's own negation rule left them in, so a later ``next``
  reaches the goal it reached before.
- In minimal logic there is no falsum eliminator, and the rules are those of
  ``A -> false`` (as Fellowship's were for ``~A``): ``elim y.`` on the right
  (a name is needed), ``elim.`` on the left.
"""

from __future__ import annotations

import re
from typing import Callable, Dict, List, Optional

from core.ac.prop import BinOp, PBin, PFalse, PTrue, Prop, PropError

__all__ = ["TacticRefused", "TACTICS", "parse_tactic", "run_tactic", "focused_goal"]

_TACTIC = re.compile(r"^\s*tactic(?:\s+(?P<name>\S+)(?P<args>.*?))?\s*\.?\s*$", re.S)


class TacticRefused(Exception):
    """A ``tactic`` line the wrapper cannot run where it stands."""


def parse_tactic(instr: str):
    """(name, [args]) of a ``tactic NAME ARGS`` step, None for any other
    step.  A ``tactic`` line without a name is refused."""
    text = str(instr).strip()
    if text.split(None, 1)[:1] != ["tactic"]:
        return None
    match = _TACTIC.match(text)
    if match is None or not match.group("name"):
        raise TacticRefused("`tactic` needs a name: `tactic neg.`")
    return match.group("name"), match.group("args").split()


# -- the focused goal, from a machine payload ------------------------------


def _goal_list(state) -> list:
    goals = state.get("goals") if isinstance(state, dict) else None
    if isinstance(goals, list) and goals and goals[0] == "goal":
        goals = [goals]
    return goals or []


def _unquote(atom):
    if isinstance(atom, str) and len(atom) >= 2 and atom[0] == '"' and atom[-1] == '"':
        return atom[1:-1]
    return atom


def _entry_names(tree) -> List[str]:
    """The names of the entries (``((name x) (prop P) (visible t))``)
    anywhere in ``tree``, a hyps, ccls or env list of a payload."""
    names = []
    if not isinstance(tree, list):
        return names
    pairs = {item[0]: _unquote(item[1]) for item in tree
             if isinstance(item, list) and len(item) == 2 and isinstance(item[0], str)}
    if "name" in pairs:
        if pairs.get("visible", "t") == "t":
            names.append(pairs["name"])
        return names
    for item in tree:
        names.extend(_entry_names(item))
    return names


def focused_goal(state) -> Optional[Dict]:
    """The focused goal of a payload: its meta, active proposition, side,
    and the names in its scope (hypotheses, conclusions, environment)."""
    goals = _goal_list(state)
    if not goals:
        return None
    try:
        index = int(state.get("current-goal-index", 1)) - 1
    except (TypeError, ValueError):
        index = 0
    goal = goals[index] if 0 <= index < len(goals) else goals[0]
    fields, names = {}, []
    for item in goal[1:]:
        if not isinstance(item, list) or not item:
            continue
        if item[0] in ("hyps", "ccls", "env"):
            names.extend(_entry_names(item[1:]))
        elif len(item) == 2:
            fields[item[0]] = _unquote(item[1])
    return {"meta": fields.get("meta"), "prop": fields.get("active-prop"),
            "side": fields.get("side"), "names": names, "count": len(goals)}


def _fresh(taken, count: int) -> List[str]:
    """The first ``count`` names H1, H2, ... not in ``taken`` - Fellowship's
    own choice of fresh names (tactics.ml, fresh_name)."""
    taken = set(taken)
    found, n = [], 1
    while len(found) < count:
        name = f"H{n}"
        if name not in taken:
            found.append(name)
            taken.add(name)
        n += 1
    return found


# -- the tactics ----------------------------------------------------------

Send = Callable[[str], dict]


def _negated(goal) -> Prop:
    """A of the focused goal's ``A -> false``, or TacticRefused."""
    try:
        prop = Prop.parse(goal["prop"])
    except (PropError, TypeError):
        prop = None
    if not (isinstance(prop, PBin) and prop.op is BinOp.IMP and isinstance(prop.right, PFalse)):
        raise TacticRefused(f"`tactic neg` needs a negation at the focused goal; "
                            f"the goal is {goal['prop']}")
    return prop.left


def _neg(send: Send, state: dict, args: List[str], *, minimal: bool, declared=()) -> dict:
    goal = focused_goal(state)
    if goal is None:
        raise TacticRefused("`tactic neg`: no open goal")
    body = _negated(goal)
    taken = set(goal["names"]) | set(declared)
    if len(args) > 1:
        raise TacticRefused("`tactic neg` takes at most one name: `tactic neg h.`")
    if goal["side"] == "rhs":
        if minimal:
            name = args[0] if args else _fresh(taken, 1)[0]
            return send(f"elim {name}.")
        if args:
            y = args[0]
            (z,) = _fresh(taken | {y}, 1)
        else:
            # Fellowship's negation rule named three binders H1, H2, H3: the
            # negation, its hypothesis and the falsum.  The hypothesis keeps
            # its name, so a step written for that rule still finds it.
            _x, y, z = _fresh(taken, 3)
        send(f"elim {y}.")
        send(f"cut ({body.to_command()}) {z}.")
        return send(f"axiom {y}.")
    if args:
        raise TacticRefused("`tactic neg` takes no name when it refutes a negation")
    state = send("elim.")
    if minimal:
        return state
    proof = (focused_goal(state) or {}).get("meta")       # the proof of A, focused
    send("next.")
    # Fellowship reverses the goals before the focused one whenever a
    # tactic is applied (tactics.ml, split_list).  Fellowship's negation
    # rule was one tactic; closing the falsum is a second one, one goal
    # further on, which would reverse the proof of A with the goals before
    # it.  `idtac` there reverses them first, so the two cancel and the goals
    # stand in the order the negation rule left them in.
    send("idtac.")
    state = send("elim.")                                 # the falsum, by its eliminator
    return _refocus(send, state, proof)


def _refocus(send: Send, state: dict, meta) -> dict:
    """Move the focus to the goal ``meta`` with the fewest ``next``/``prev``."""
    metas = [focused_goal({"goals": [g], "current-goal-index": 1})["meta"]
             for g in _goal_list(state)]
    if meta not in metas:
        return state
    try:
        here = int(state.get("current-goal-index", 1)) - 1
    except (TypeError, ValueError):
        here = 0
    there, n = metas.index(meta), len(metas)
    forward = (there - here) % n
    step, count = ("next.", forward) if forward <= n - forward else ("prev.", n - forward)
    for _ in range(count):
        state = send(step)
    return state


def _co_negated(goal) -> Prop:
    """A of the focused goal's ``true - A``, or TacticRefused."""
    try:
        prop = Prop.parse(goal["prop"])
    except (PropError, TypeError):
        prop = None
    if not (isinstance(prop, PBin) and prop.op is BinOp.MINUS and isinstance(prop.left, PTrue)):
        raise TacticRefused(f"`tactic coneg` needs a co-negation at the focused goal; "
                            f"the goal is {goal['prop']}")
    return prop.right


def _coneg(send: Send, state: dict, args: List[str], *, minimal: bool, declared=()) -> dict:
    """Co-negation, ``-A := true - A``, the dual of ``tactic neg``.

    - proving ``-A`` (the focused goal on the right): ``e*_T_``, leaving
      the refutation ``e`` of ``A`` as the goal: ``elim.``, then the
      ``true`` it leaves is proved by its constructor (``next. idtac.
      elim.``) and the focus goes back - the dual of refuting ``~A``;
    - refuting ``-A`` (on the left): ``λ̄x:A.μ̃z:true.<t||x>``, leaving the
      proof ``t`` of ``A`` as the goal: ``elim x. idtac. cut (A) z. next.
      idtac. axiom x.`` and the focus back - the dual of proving ``~A``.
      ``tactic coneg x.`` names the conclusion ``x``.

    The goals are left as one Fellowship tactic would leave them: in the
    place of the focused goal, the goals before it reversed (see
    ``_neg``); the ``idtac`` steps make up for the extra tactics.  The
    rules are the same in every logic: neither uses the falsum."""
    goal = focused_goal(state)
    if goal is None:
        raise TacticRefused("`tactic coneg`: no open goal")
    body = _co_negated(goal)
    taken = set(goal["names"]) | set(declared)
    if len(args) > 1:
        raise TacticRefused("`tactic coneg` takes at most one name: `tactic coneg x.`")
    if goal["side"] == "rhs":
        if args:
            raise TacticRefused("`tactic coneg` takes no name when it proves a co-negation")
        state = send("elim.")
        refutation = (focused_goal(state) or {}).get("meta")   # the refutation of A
        send("next.")
        send("idtac.")
        state = send("elim.")                                   # true, by its constructor
        return _refocus(send, state, refutation)
    x = args[0] if args else _fresh(taken, 1)[0]
    (z,) = _fresh(taken | {x}, 1)
    send(f"elim {x}.")
    send("idtac.")
    state = send(f"cut ({body.to_command()}) {z}.")
    proof = (focused_goal(state) or {}).get("meta")             # the proof of A
    send("next.")
    send("idtac.")
    state = send(f"axiom {x}.")
    return _refocus(send, state, proof)


#: name -> procedure(send, state, args, minimal=..., declared=...) -> state
TACTICS: Dict[str, Callable] = {"neg": _neg, "coneg": _coneg}


def run_tactic(instr: str, send: Send, state: dict, *, minimal: bool, declared=()) -> dict:
    """Elaborate the ``tactic`` step ``instr`` at the focused goal of
    ``state``, sending its Fellowship commands with ``send``; the state
    after the last.  TacticRefused if it cannot run there."""
    name, args = parse_tactic(instr)
    procedure = TACTICS.get(name)
    if procedure is None:
        known = ", ".join(sorted(TACTICS))
        raise TacticRefused(f"`tactic {name}`: there is no such tactic (known: {known})")
    return procedure(send, state, args, minimal=minimal, declared=declared)
