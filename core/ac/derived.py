"""Derived connectives: the wrapper's own, which Fellowship never sees.

A derived connective is defined by a proposition over Fellowship's
connectives (tasks.org, aida-derived-negation):

- negation, ``~A := A -> false``;
- co-negation, its dual, ``-A := true - A`` (a ``-`` with no left operand).

The wrapper keeps the derived form in its own proposition AST, where the
user wrote it, and *elaborates* it - replaces it by its definition - in
everything it sends to the prover.  The graph compares propositions
elaborated, so ``~A`` and ``A -> false`` are one statement.

"Elaborate" rather than "unfold": unfolding is what core/dc/unfold.py does
to a debate.
"""

from __future__ import annotations

import re

from core.ac.prop import BinOp, PApp, PBin, PCoNeg, PFalse, PNeg, PQuant, PTrue, Prop

__all__ = ["elaborate", "elaborate_command", "written_propositions", "has_derived",
           "DERIVED_SYMBOLS"]

#: The characters that can only stand for negation; co-negation is a ``-``
#: with no left operand (``has_derived``).
DERIVED_SYMBOLS = ("~", "¬")

#: What can end a left operand: a name or a first-order term, a closing
#: bracket, a referent; after one of these a ``-`` is subtraction.
_OPERAND_END = re.compile(r"[A-Za-z0-9_')\]]")


def has_derived(text) -> bool:
    """Whether ``text`` may hold a derived connective: a negation sign, or
    a ``-`` that is not an arrow and has no left operand (co-negation).
    Text in double quotes is not looked at."""
    text = re.sub(r'"[^"]*"', '""', str(text or ""))
    if any(symbol in text for symbol in DERIVED_SYMBOLS):
        return True
    for match in re.finditer(r"-(?!>)", text):
        before = text[:match.start()].rstrip()
        if not before or not _OPERAND_END.match(before[-1]):
            return True
    return False


def elaborate(p: Prop) -> Prop:
    """``p`` with every derived connective replaced by its definition."""
    if isinstance(p, PNeg):
        return PBin(elaborate(p.body), BinOp.IMP, PFalse())
    if isinstance(p, PCoNeg):
        return PBin(PTrue(), BinOp.MINUS, elaborate(p.body))
    if isinstance(p, PBin):
        return PBin(elaborate(p.left), p.op, elaborate(p.right))
    if isinstance(p, PApp):
        return PApp(elaborate(p.pred), p.arg)
    if isinstance(p, PQuant):
        return PQuant(p.quantifier, p.names, p.sort, elaborate(p.body))
    # PTrue, PFalse, PSym carry no subpropositions.
    return p


def elaborate_command(command: str) -> str:
    """A Fellowship command with the derived connectives in its
    propositions elaborated; the rest of the command is left as written.

    In Fellowship's command grammar (parser.mly) a proposition is always a
    ``delimited_p_expr``, a group in parentheses, while sorts and
    first-order terms are grouped with brackets.  So each parenthesised
    group at the top level of a command, outside double quotes and
    brackets, is a proposition.  A group the proposition parser cannot read
    is left as it is, and Fellowship refuses it.
    """
    if not has_derived(command):
        return command
    out = []
    i, n = 0, len(command)
    brackets = 0
    while i < n:
        ch = command[i]
        if ch == '"':
            end = command.find('"', i + 1)
            end = n if end < 0 else end + 1
            out.append(command[i:end])
            i = end
            continue
        if ch == "[":
            brackets += 1
        elif ch == "]":
            brackets = max(0, brackets - 1)
        elif ch == "(" and brackets == 0:
            close = _matching_paren(command, i)
            if close is not None:
                group = command[i + 1:close]
                out.append("(" + _elaborate_group(group) + ")")
                i = close + 1
                continue
        out.append(ch)
        i += 1
    return "".join(out)


_NAMED = re.compile(
    r"^\s*(?P<head>declare|theorem|antitheorem)\s+(?P<body>.*?)\s*\.?\s*$", re.S)
_LABEL = re.compile(r"(?P<names>[A-Za-z_]\w*(?:\s*,\s*[A-Za-z_]\w*)*)\s*:\s*(?:\[[^\]]*\]\s*)?\(")


def written_propositions(command: str) -> dict:
    """{name: proposition as written} for the names a ``declare``,
    ``theorem`` or ``antitheorem`` command gives a proposition to:
    ``declare r : (~Q -> P).`` gives ``{"r": "~Q -> P"}``.  Fellowship
    reports a declaration back elaborated; this is what the user wrote."""
    match = _NAMED.match(command)
    if match is None:
        return {}
    body = match.group("body")
    found = {}
    position = 0
    while True:
        label = _LABEL.search(body, position)
        if label is None:
            return found
        start = label.end() - 1
        close = _matching_paren(body, start)
        if close is None:
            return found
        text = body[start + 1:close].strip()
        for name in label.group("names").split(","):
            found[name.strip()] = text
        position = close + 1


def _matching_paren(text: str, start: int):
    depth = 0
    for j in range(start, len(text)):
        if text[j] == "(":
            depth += 1
        elif text[j] == ")":
            depth -= 1
            if depth == 0:
                return j
    return None


def _elaborate_group(group: str) -> str:
    if not has_derived(group):
        return group
    from core.ac.prop import PropError
    try:
        return elaborate(Prop.parse(group)).to_command()
    except PropError:
        return group
