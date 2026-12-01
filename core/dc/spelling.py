"""The user's spelling of the propositions in a proof term.

Fellowship sees every derived connective elaborated (core/ac/derived.py),
so the propositions in the terms and goals it returns are elaborated too:
``~A`` comes back as ``A -> false``.  This module reads a term from its root
down and gives each node the proposition as the user spelled it, as far as
the user's own text decides it: the conclusion, the declarations, and the
cut formulas written in the argument's steps.  Each subterm's proposition
follows from its parent's by the rule the parent applies, and a variable
has the proposition its binder gave it.

Two uses (tasks.org, aida-derived-negation):

- the proposition of an open goal as written (``spelled_goals``) decides
  whether ``elim`` may be applied there - a derived connective is
  decomposed only by its own tactic (core/dc/tactics.py), so ``elim`` on a
  goal the user wrote as ``~A`` is refused although Fellowship sees
  ``A -> false``;
- a term read back from Fellowship gets the user's spelling back in its
  annotations (``fold_spelling``), so what the wrapper shows and renders
  says ``~A`` where the user wrote it.
"""

from __future__ import annotations

import re
from typing import Dict, Optional

from core.ac.ast import (
    Admal, Cons, DI, Deleg, DestructTermsPairFO, Geled, Goal, ID, Lamda, LamdaFO, Laog,
    ConsFO, Mu, Mutilde, Sonc, TermsPairFO,
)
from core.ac.derived import elaborate, has_derived
from core.ac.prop import BinOp, PBin, PCoNeg, PFalse, PNeg, PQuant, PTrue, Prop, PropError, TSym

__all__ = ["SpellingWalk", "written_cuts", "spelled_goals", "fold_spelling"]

_CUT = re.compile(r"^\s*cut\s*\((?P<prop>.*)\)\s*(?P<name>[A-Za-z_]\w*)\s*\.?\s*$", re.S)

def written_cuts(instructions) -> Dict[str, str]:
    """{binder: cut formula as written} for every ``cut (P) x`` step."""
    found = {}
    for instr in instructions or ():
        match = _CUT.match(str(instr))
        if match:
            found[match.group("name")] = match.group("prop")
    return found


def _parse(text) -> Optional[Prop]:
    if text is None:
        return None
    if isinstance(text, Prop):
        return text
    try:
        return Prop.parse(str(text))
    except PropError:
        return None


def _same(a: Optional[Prop], b: Optional[Prop]) -> bool:
    """Whether two propositions are one statement, derived connectives
    elaborated (first-order terms compared too)."""
    if a is None or b is None:
        return False
    return elaborate(a).canonical() == elaborate(b).canonical()


def _split_imp(p: Optional[Prop]):
    """(A, B) of a spelled A -> B, or of ~A read as A -> false."""
    if isinstance(p, PNeg):
        return p.body, PFalse()
    if isinstance(p, PBin) and p.op is BinOp.IMP:
        return p.left, p.right
    return None, None


def _split_minus(p: Optional[Prop]):
    """(A, B) of a spelled A - B, or of -B read as true - B."""
    if isinstance(p, PCoNeg):
        return PTrue(), p.body
    if isinstance(p, PBin) and p.op is BinOp.MINUS:
        return p.left, p.right
    return None, None


def _instance(p: Optional[Prop], term) -> Optional[Prop]:
    if not isinstance(p, PQuant):
        return None
    try:
        return p.instantiate(term if not isinstance(term, str) else TSym(term))
    except Exception:
        return None


class SpellingWalk:
    """One walk over a term: ``goals`` maps each open site to its spelled
    proposition."""

    def __init__(self, declarations=None, cuts=None, *, fold: bool = False):
        self.declarations = declarations or {}
        self.cuts = cuts or {}
        #: write the spelled propositions back into the term's annotations
        self.fold = fold
        self.goals: Dict[str, Prop] = {}

    def _write(self, owner, here: Optional[Prop]) -> None:
        """With ``fold``, give ``owner`` (a node or binder carrying a
        ``prop``) its proposition as written, where that holds a derived
        connective; any other annotation stays as Fellowship printed it."""
        if not self.fold or here is None:
            return
        if getattr(owner, "prop", None) is None and not isinstance(owner, (Cons, Sonc)):
            return                      # a cell has no annotation of its own to replace
        text = str(here)
        if has_derived(text):
            owner.prop = text

    # -- what a node stands for ---------------------------------------------

    def _checked(self, spelled: Optional[Prop], annotation) -> Optional[Prop]:
        """``spelled`` where it is the statement the node's own annotation
        says (if it has one); otherwise the annotation as Fellowship wrote
        it.  A spelling that does not fit is never carried on."""
        reported = _parse(annotation)
        if spelled is None:
            return reported
        if reported is None or _same(spelled, reported):
            return spelled
        return reported

    def _variable(self, name, env) -> Optional[Prop]:
        if name in env:
            return env[name]
        return _parse(self.declarations.get(name))

    def _cut_formula(self, node, env) -> Optional[Prop]:
        """The cut formula of the command inside a mu or mu-tilde: a side's
        variable decides it, then a written ``cut (P) x`` for its binder,
        then what enrichment found."""
        reported = _parse(getattr(node, "contr", None))
        for side in (node.term, node.context):
            if isinstance(side, (DI, ID)):
                spelled = self._variable(side.name, env)
                if spelled is not None and (reported is None or _same(spelled, reported)):
                    return spelled
        binder = node.id.name if isinstance(node, Mu) else node.di.name
        written = _parse(self.cuts.get(binder))
        if written is not None and (reported is None or _same(written, reported)):
            return written
        return reported

    # -- the walk ------------------------------------------------------------

    def walk(self, node, spelled: Optional[Prop], env: Optional[Dict[str, Prop]] = None) -> None:
        env = dict(env or {})
        if isinstance(node, Mu):
            here = self._checked(spelled, node.prop)
            self._write(node, here)
            env[node.id.name] = here
            cut = self._cut_formula(node, env)
            self.walk(node.term, cut, env)
            self.walk(node.context, cut, env)
        elif isinstance(node, Mutilde):
            here = self._checked(spelled, node.prop)
            self._write(node, here)
            env[node.di.name] = here
            cut = self._cut_formula(node, env)
            self.walk(node.term, cut, env)
            self.walk(node.context, cut, env)
        elif isinstance(node, Lamda):
            left, right = _split_imp(spelled)
            env[node.di.di.name] = self._checked(left, node.di.prop)
            self._write(node.di, env[node.di.di.name])
            self.walk(node.term, right, env)
        elif isinstance(node, Cons):
            self._write(node, spelled)
            left, right = _split_imp(spelled)
            self.walk(node.term, left, env)
            self.walk(node.context, right, env)
        elif isinstance(node, Sonc):
            self._write(node, spelled)
            left, right = _split_minus(spelled)
            self.walk(node.context, right, env)
            self.walk(node.term, left, env)
        elif isinstance(node, Admal):
            left, right = _split_minus(spelled)
            env[node.id.id.name] = self._checked(right, node.id.prop)
            self._write(node.id, env[node.id.id.name])
            self.walk(node.context, left, env)
        elif isinstance(node, LamdaFO):
            self.walk(node.term, _instance(spelled, node.var), env)
        elif isinstance(node, DestructTermsPairFO):
            self.walk(node.context, _instance(spelled, node.var), env)
        elif isinstance(node, ConsFO):
            self.walk(node.context, _instance(spelled, node.fo_term), env)
        elif isinstance(node, TermsPairFO):
            self.walk(node.term, _instance(spelled, node.witness), env)
        elif isinstance(node, (Goal, Laog, Deleg, Geled)):
            here = self._checked(spelled, getattr(node, "prop", None))
            self._write(node, here)
            if here is not None:
                self.goals[str(node.number)] = here


def spelled_goals(body, conclusion, declarations=None, instructions=None) -> Dict[str, Prop]:
    """{site: its proposition as written} for the open sites of ``body``,
    a term whose root states ``conclusion`` (as written)."""
    walk = SpellingWalk(declarations, written_cuts(instructions))
    walk.walk(body, _parse(conclusion))
    return walk.goals


def fold_spelling(body, conclusion, declarations=None, instructions=None) -> Dict[str, Prop]:
    """Write the user's spelling back into the annotations of ``body``, a
    term Fellowship returned for an argument concluding ``conclusion``:
    where the user wrote ``~A``, the term says ``~A`` again, not
    ``A -> false``.  Gives the open sites' propositions as written."""
    walk = SpellingWalk(declarations, written_cuts(instructions), fold=True)
    walk.walk(body, _parse(conclusion))
    return walk.goals
