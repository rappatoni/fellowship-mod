"""Term transformations kept from the legacy reducer (tasks.org,
aida-retire-deprecated-term-commands): ``_var_occurs``, the root
eta-reduction applied to a registered body, and ``ThetaExpander``.
Normalisation is ``core.comp.oracle_terms.normalize_strong``, run by
evaluation (core/comp/evaluate.py)."""

import logging
from copy import deepcopy
from core.comp.visitor import ProofTermVisitor
from core.ac.ast import (ProofTerm, Term, Context, Mu, Mutilde, Lamda, Goal, Laog, Deleg, Geled, ID, DI,
                         FirstOrderNotSupported, first_order_node)

logger = logging.getLogger(__name__)


def _var_occurs(name: str, node: ProofTerm) -> bool:
    """Return True iff *name* appears free inside *node*."""
    if isinstance(node, (ID, DI)):
        return node.name == name
    if isinstance(node, Lamda):
        # variable shadowing inside lamda binder (node.di.di.name)
        if node.di.di.name == name:
            return False  # bound, not free
    if isinstance(node, Mu):
        if node.id.name == name:
            return False
    if isinstance(node, Mutilde):
        if node.di.name == name:
            return False
    # recurse
    for child in getattr(node, 'term', None), getattr(node, 'context', None):
        if child and _var_occurs(name, child):
            return True
    return False


class EtaReducer:
    """
    One-step η-reduction on the root node only:
      - μ α . < t || α >   → t
      - μ' x . < x || t >  → t
    """
    def __init__(self, *, verbose: bool = True):
        self.verbose = verbose

    def reduce(self, root: ProofTerm) -> ProofTerm:
        found = first_order_node(root)
        if found is not None:
            raise FirstOrderNotSupported("Eta reduction", found)
        # μ α . < t || α >  →  t
        if isinstance(root, Mu) and isinstance(root.context, ID) and root.context.name == root.id.name:
            if self.verbose:
                logger.debug("eta-reduce at root: μ %s . < t || %s >", root.id.name, root.id.name)
            return deepcopy(root.term)
        # μ' x . < x || t >  →  t
        if isinstance(root, Mutilde) and isinstance(root.term, DI) and root.term.name == root.di.name:
            if self.verbose:
                logger.debug("eta-reduce at root: μ' %s . < %s || t >", root.di.name, root.di.name)
            return deepcopy(root.context)
        # no η-redex at root
        return root

class ThetaExpander(ProofTermVisitor):
    """
    Default-eta exposure: selectively expose grafting targets for one proposition
    on one polarity side, but stop before introducing one of the four
    bureaucratic default redexes.

    Modes:
      - mode='term'    → expose term-side targets of proposition A
      - mode='context' → expose context-side targets of proposition A
    """
    def __init__(self, target_prop: str, mode: str = "term", *, expand_defaults: str = "also", allow_strict: bool = False, strict_names=None, verbose: bool = False):
        self.target_prop = target_prop
        self.mode = mode  # 'term' | 'context'
        self.expand_defaults = expand_defaults  # 'no' | 'only' | 'also'
        self.allow_strict = allow_strict
        self.strict_names = set(strict_names or ())
        self.verbose = verbose
        self._i = 0
        self.changed = False
        self.found_target = False
        if self.mode not in {"term", "context"}:
            raise ValueError(f"ThetaExpander: invalid mode '{self.mode}'")
        if self.expand_defaults not in {"no", "only", "also"}:
            raise ValueError(f"ThetaExpander: invalid expand_defaults '{self.expand_defaults}'")

    def _fresh_label(self, kind: str) -> str:
        self._i += 1
        return f"Alt{kind}{self._i}"

    def _is_default_term_leaf(self, node) -> bool:
        return isinstance(node, Goal) and getattr(node, "prop", None) == self.target_prop

    def _is_default_context_leaf(self, node) -> bool:
        return isinstance(node, Laog) and getattr(node, "prop", None) == self.target_prop

    def _is_bureaucratic_default_term(self, node) -> bool:
        A = self.target_prop
        if self._is_default_term_leaf(node):
            return True
        if isinstance(node, Mu) and getattr(node, "prop", None) == A:
            term_prop = getattr(getattr(node, "term", None), "prop", None)
            context_prop = getattr(getattr(node, "context", None), "prop", None)
            if term_prop == A and context_prop == A:
                return self._is_bureaucratic_default_term(node.term) or self._is_bureaucratic_default_context(node.context)
        if isinstance(node, Mutilde) and getattr(node, "prop", None) == A:
            term_prop = getattr(getattr(node, "term", None), "prop", None)
            context_prop = getattr(getattr(node, "context", None), "prop", None)
            if term_prop == A and context_prop == A:
                return self._is_bureaucratic_default_term(node.term) or self._is_bureaucratic_default_context(node.context)
        return False

    def _is_bureaucratic_default_context(self, node) -> bool:
        A = self.target_prop
        if self._is_default_context_leaf(node):
            return True
        if isinstance(node, Mu) and getattr(node, "prop", None) == A:
            term_prop = getattr(getattr(node, "term", None), "prop", None)
            context_prop = getattr(getattr(node, "context", None), "prop", None)
            if term_prop == A and context_prop == A:
                return self._is_bureaucratic_default_term(node.term) or self._is_bureaucratic_default_context(node.context)
        if isinstance(node, Mutilde) and getattr(node, "prop", None) == A:
            term_prop = getattr(getattr(node, "term", None), "prop", None)
            context_prop = getattr(getattr(node, "context", None), "prop", None)
            if term_prop == A and context_prop == A:
                return self._is_bureaucratic_default_term(node.term) or self._is_bureaucratic_default_context(node.context)
        return False

    def _is_default_target(self, node) -> bool:
        if self.mode == "term":
            return self._is_bureaucratic_default_term(node)
        return self._is_bureaucratic_default_context(node)

    def _is_strict_term_leaf(self, node) -> bool:
        return (
            self.mode == "term"
            and isinstance(node, (ID, DI))
            and getattr(node, "name", None) in self.strict_names
            and getattr(node, "prop", None) == self.target_prop
        )

    def _is_strict_context_leaf(self, node) -> bool:
        return (
            self.mode == "context"
            and isinstance(node, (ID, DI))
            and getattr(node, "name", None) in self.strict_names
            and getattr(node, "prop", None) == self.target_prop
        )

    def _is_strict_target(self, node) -> bool:
        return self._is_strict_term_leaf(node) or self._is_strict_context_leaf(node)

    def _contains_open_or_delegation_leaf(self, node) -> bool:
        if isinstance(node, (Goal, Laog, Deleg, Geled)):
            return True
        for child in getattr(node, 'term', None), getattr(node, 'context', None):
            if child is not None and self._contains_open_or_delegation_leaf(child):
                return True
        return False

    def _contains_strict_leaf(self, node) -> bool:
        if isinstance(node, (ID, DI)) and getattr(node, "name", None) in self.strict_names:
            return getattr(node, "prop", None) == self.target_prop
        for child in getattr(node, 'term', None), getattr(node, 'context', None):
            if child is not None and self._contains_strict_leaf(child):
                return True
        return False

    def _is_strict_proof_target(self, node) -> bool:
        if getattr(node, "prop", None) != self.target_prop:
            return False
        if self.mode == "term" and not isinstance(node, Term):
            return False
        if self.mode == "context" and not isinstance(node, Context):
            return False
        return self._contains_strict_leaf(node) and not self._contains_open_or_delegation_leaf(node)

    def _strict_leaf_as_open_target(self, node):
        A = self.target_prop
        if self._is_strict_term_leaf(node):
            self.changed = True
            return Goal(self._fresh_label("StrictT"), A)
        if self._is_strict_context_leaf(node):
            self.changed = True
            return Laog(self._fresh_label("StrictC"), A)
        return node

    def _allow_target(self, node) -> bool:
        if self._is_strict_proof_target(node):
            return self.allow_strict
        is_default = self._is_default_target(node)
        if self.expand_defaults == "only":
            return is_default
        if self.expand_defaults == "no":
            return not is_default
        return True

    def _is_target_term(self, node) -> bool:
        if not (
            self.mode == "term"
            and isinstance(node, Term)
            and getattr(node, "prop", None) == self.target_prop
        ):
            return False
        return self._allow_target(node)

    def _is_target_context(self, node) -> bool:
        if not (
            self.mode == "context"
            and isinstance(node, Context)
            and getattr(node, "prop", None) == self.target_prop
        ):
            return False
        return self._allow_target(node)

    def _is_target(self, node) -> bool:
        return self._is_target_term(node) or self._is_target_context(node)

    def _is_exposed_term_target(self, node) -> bool:
        A = self.target_prop
        return (
            isinstance(node, Mu)
            and node.prop == A
            and isinstance(node.id, ID)
            and node.id.name == "alt"
            and isinstance(node.term, Mu)
            and node.term.prop == A
            and isinstance(node.term.id, ID)
            and node.term.id.name == "_"
            and isinstance(node.term.context, ID)
            and node.term.context.name == "alt"
            and isinstance(node.context, Laog)
            and node.context.prop == A
        )

    def _is_exposed_context_target(self, node) -> bool:
        A = self.target_prop
        return (
            isinstance(node, Mutilde)
            and node.prop == A
            and isinstance(node.di, DI)
            and node.di.name == "alt"
            and isinstance(node.term, Goal)
            and node.term.prop == A
            and isinstance(node.context, Mutilde)
            and node.context.prop == A
            and isinstance(node.context.di, DI)
            and node.context.di.name == "_"
            and isinstance(node.context.term, DI)
            and node.context.term.name == "alt"
        )

    def _is_exposed_target(self, node) -> bool:
        if self.mode == "term":
            return self._is_exposed_term_target(node)
        return self._is_exposed_context_target(node)

    def _expand_term(self, node):
        A = self.target_prop
        t = deepcopy(node)
        inner = Mu(ID("_", A), A, t, ID("alt", A))
        altc = Laog(self._fresh_label("C"), A)
        self.changed = True
        return Mu(ID("alt", A), A, inner, altc)

    def _expand_context(self, node):
        A = self.target_prop
        c = deepcopy(node)
        altt = Goal(self._fresh_label("T"), A)
        inner = Mutilde(DI("_", A), A, DI("alt", A), c)
        self.changed = True
        return Mutilde(DI("alt", A), A, altt, inner)

    def _expand_candidate(self, node):
        if self.mode == "term":
            return self._expand_term(node)
        return self._expand_context(node)

    def _is_bureaucratic_mu(self, expr) -> bool:
        A = self.target_prop
        return (
            isinstance(expr, Mu)
            and expr.prop == A
            and isinstance(expr.term, Term)
            and getattr(expr.term, "prop", None) == A
            and isinstance(expr.context, Context)
            and getattr(expr.context, "prop", None) == A
        )

    def _is_bureaucratic_mutilde(self, expr) -> bool:
        A = self.target_prop
        return (
            isinstance(expr, Mutilde)
            and expr.prop == A
            and isinstance(expr.term, Term)
            and getattr(expr.term, "prop", None) == A
            and isinstance(expr.context, Context)
            and getattr(expr.context, "prop", None) == A
        )

    def _matches_term_default_redex_core(self, expr) -> bool:
        A = self.target_prop
        return (
            isinstance(expr, Mu)
            and expr.prop == A
            and isinstance(expr.id, ID)
            and isinstance(expr.term, Mu)
            and expr.term.prop == A
            and isinstance(expr.term.id, ID)
            and expr.term.id.name == "_"
            and isinstance(expr.term.term, Term)
            and getattr(expr.term.term, "prop", None) == A
            and isinstance(expr.term.context, ID)
            and expr.term.context.prop == A
            and expr.term.context.name == expr.id.name
            and isinstance(expr.context, Laog)
            and expr.context.prop == A
        )

    def _matches_context_default_redex_core(self, expr) -> bool:
        A = self.target_prop
        return (
            isinstance(expr, Mutilde)
            and expr.prop == A
            and isinstance(expr.di, DI)
            and isinstance(expr.term, Goal)
            and expr.term.prop == A
            and isinstance(expr.context, Mutilde)
            and expr.context.prop == A
            and isinstance(expr.context.di, DI)
            and expr.context.di.name == "_"
            and isinstance(expr.context.term, DI)
            and expr.context.term.prop == A
            and expr.context.term.name == expr.di.name
            and isinstance(expr.context.context, Context)
            and getattr(expr.context.context, "prop", None) == A
        )

    def _matches_bureaucratic_term_redex_mu(self, expr) -> bool:
        return self._is_bureaucratic_mu(expr) and self._matches_term_default_redex_core(expr.term)

    def _matches_bureaucratic_context_redex_mutilde(self, expr) -> bool:
        return self._is_bureaucratic_mutilde(expr) and self._matches_context_default_redex_core(expr.context)

    def _matches_bureaucratic_term_redex_mutilde(self, expr) -> bool:
        return self._is_bureaucratic_mutilde(expr) and self._matches_term_default_redex_core(expr.term)

    def _matches_bureaucratic_context_redex_mu(self, expr) -> bool:
        return self._is_bureaucratic_mu(expr) and self._matches_context_default_redex_core(expr.context)

    def _matches_any_bureaucratic_default_redex(self, expr) -> bool:
        return (
            self._matches_bureaucratic_term_redex_mu(expr)
            or self._matches_bureaucratic_context_redex_mutilde(expr)
            or self._matches_bureaucratic_term_redex_mutilde(expr)
            or self._matches_bureaucratic_context_redex_mu(expr)
        )

    def _replace_child_in_parent(self, parent, slot: str, new_child):
        if parent is None:
            return deepcopy(new_child)
        replaced = deepcopy(parent)
        if slot == "term" and hasattr(parent, "term"):
            replaced.term = deepcopy(new_child)
            return replaced
        if slot == "context" and hasattr(parent, "context"):
            replaced.context = deepcopy(new_child)
            return replaced
        raise ValueError(f"parent has no child slot '{slot}'")

    def _introduced_bureaucratic_redex_in_expansion(self, original, expanded) -> bool:
        if self.mode == "term":
            if not isinstance(expanded, Mu):
                return False
            if self._is_bureaucratic_default_term(original):
                return False
            return self._matches_any_bureaucratic_default_redex(expanded)
        if not isinstance(expanded, Mutilde):
            return False
        if self._is_bureaucratic_default_context(original):
            return False
        return self._matches_any_bureaucratic_default_redex(expanded)

    def _introduced_bureaucratic_redex_in_parent(self, original, parent, slot: str | None, expanded) -> bool:
        if parent is None or slot not in {"term", "context"}:
            return False
        enclosing = self._replace_child_in_parent(parent, slot, expanded)
        return self._matches_any_bureaucratic_default_redex(enclosing)

    def _would_introduce_bureaucratic_default_redex(self, node, parent, slot: str | None = None) -> bool:
        expanded = self._expand_candidate(node)
        blocked_in_expansion = self._introduced_bureaucratic_redex_in_expansion(node, expanded)
        blocked_in_parent = self._introduced_bureaucratic_redex_in_parent(node, parent, slot, expanded)
        blocked = blocked_in_expansion or blocked_in_parent
        if self.verbose:
            logger.debug(
                "ThetaExpander candidate %s under parent %s at slot %s blocked_in_expansion=%s blocked_in_parent=%s blocked=%s",
                getattr(node, "pres", repr(node)),
                getattr(parent, "pres", repr(parent)) if parent is not None else "<root>",
                slot,
                blocked_in_expansion,
                blocked_in_parent,
                blocked,
            )
        return blocked

    def _visit_children(self, node):
        new = deepcopy(node)
        if hasattr(new, 'term') and new.term is not None:
            new.term = self.visit(new.term, parent=new, slot="term")
        if hasattr(new, 'context') and new.context is not None:
            new.context = self.visit(new.context, parent=new, slot="context")
        return new

    def visit(self, node, parent=None, slot: str | None = None):
        if node is None:
            return None

        if self._is_target(node):
            self.found_target = True
            if self._is_exposed_target(node):
                return deepcopy(node)

            new = self._visit_children(node)
            if self._is_strict_target(new):
                new = self._strict_leaf_as_open_target(new)

            if self._is_exposed_target(new):
                return new
            if self.allow_strict and self._is_strict_proof_target(node):
                parent_pres = getattr(parent, "pres", repr(parent)) if parent is not None else "<root>"
                logger.debug(
                    "Exposing %s-side strict target: %s (parent: %s, slot: %s, expand_defaults=%s, allow_strict=%s)",
                    self.mode,
                    getattr(new, "pres", repr(new)),
                    parent_pres,
                    slot,
                    self.expand_defaults,
                    self.allow_strict,
                )
                return self._expand_candidate(new)
            if self._would_introduce_bureaucratic_default_redex(new, parent, slot=slot):
                return new
            parent_pres = getattr(parent, "pres", repr(parent)) if parent is not None else "<root>"
            logger.debug(
                "Exposing %s-side default-eta target: %s (parent: %s, slot: %s, expand_defaults=%s, allow_strict=%s)",
                self.mode,
                getattr(new, "pres", repr(new)),
                parent_pres,
                slot,
                self.expand_defaults,
                self.allow_strict,
            )
            return self._expand_candidate(new)

        return self._visit_children(node)
