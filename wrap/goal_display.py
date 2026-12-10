"""The text a person reads for a reply of the kernel backend (kernel/PLAN.md 4.4, M7), from the
state dictionary of its payload, laid out as Fellowship's human text: the messages after "> ",
then the term and the goals left, the focused goal's sequent with ``|-----``.

What the wrapper reads in it is Fellowship's wording of the messages (``_toggle_logic`` reads
the logic note; a refusal's text is shown in the REPL); those are verbatim.  Fellowship's
"Natural language" paragraph is not produced: nothing reads it.
AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

INDENT = "      "


def _unicode(text: str) -> str:
    from core.dc.argument import Argument
    return Argument._normalize_pt_to_unicode(text)


def _entries(node):
    from wrap.backends.compare import _entries as entries
    return [dict(e) for e in entries(node)]


def _goal_parts(goal):
    parts = {}
    for item in goal[1:]:
        if isinstance(item, list) and item:
            parts[item[0]] = item
    return parts


def goals_text(state) -> list:
    goals = state.get("goals") or []
    if goals and goals[0] == "goal":
        goals = [goals]
    if not goals:
        return []
    try:
        focus = int(state.get("current-goal-index") or 1)
    except ValueError:
        focus = 1
    lines = []
    term = state.get("proof-term")
    if term:
        lines += ["Proof term: ", _unicode(term), ""]
    n = len(goals)
    lines.append(f"{n} goal{'s' if n > 1 else ''} yet to prove!")
    goal = goals[min(max(focus, 1), n) - 1]
    parts = _goal_parts(goal)
    env = _entries(parts.get("env", ["env"]))
    lines += [f"{e.get('name')}:{e.get('sort')}" for e in env]
    lines.append("")
    meta = (parts.get("meta") or [None, "?"])[1]
    kind = (parts.get("kind") or [None, "goal"])[1]
    side = (parts.get("side") or [None, "rhs"])[1]
    prop = _unicode((parts.get("active-prop") or [None, ""])[1])
    hyps = [f"{h.get('name')}:{_unicode(h.get('prop', ''))}" for h in _entries(parts.get("hyps", ["hyps"]))]
    ccls = [f"{c.get('name')}:{_unicode(c.get('prop', ''))}" for c in _entries(parts.get("ccls", ["ccls"]))]
    if side == "rhs":
        site = ("!" if kind == "delegation" else "?") + meta
        lines += list(reversed(hyps)) + [f" |-----  {site}", f"*:{prop}"] + list(reversed(ccls))
    else:
        site = meta + ("!" if kind == "delegation" else "?")
        lines += [f"*:{prop}"] + list(reversed(hyps)) + [f" |-----  {site}"] + list(reversed(ccls))
    return lines


def human(state) -> str:
    """The reply as a person reads it."""
    lines = []
    for e in state.get("errors") or []:
        lines.append(e)
    for w in state.get("warnings") or []:
        lines.append(w)
    for m in state.get("notes") or []:
        lines.append(m)
    lines += goals_text(state) if state.get("mode") != "idle" else []
    if not lines:
        return ""
    return "> " + f"\n{INDENT}".join(lines)
