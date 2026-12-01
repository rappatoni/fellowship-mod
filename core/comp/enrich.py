from typing import Optional, Dict, Any
import logging, warnings
from core.comp.visitor import ProofTermVisitor
from contextlib import contextmanager

from core.ac.ast import (
    Mu, Mutilde, Lamda, Admal, Cons, Sonc, Goal, Laog, Deleg, Geled, ID, DI,
    LamdaFO, ConsFO, TermsPairFO, DestructTermsPairFO,
)
from core.ac.prop import BinOp, PBin, PQuant, Prop, PropError, Quantifier, TSym

logger = logging.getLogger(__name__)


def _cell_from_command(node) -> None:
    """An elimination cell whose type cannot be built from its halves - a
    tail of falsum ``a * _F_`` has none, ``_F_`` being flagged, not typed -
    takes the type of the command it is cut against, the other half's.
    So the cell of ``mu'H:~A.< H || ?:A * _F_ >`` is ~A, in the spelling
    the argument wrote (tasks.org, aida-negation-cell-horn).  Likewise a
    universal instantiation ``t * c`` and an existential introduction
    ``(t, v)``, whose types cannot be recovered from their halves (see
    ``visit_ConsFO``): they are the rule or the existential they are cut
    against (aida-first-order-reduction)."""
    for cell, other in ((node.context, node.term), (node.term, node.context)):
        untyped = cell.prop is None if isinstance(cell, (Cons, Sonc, ConsFO, TermsPairFO, LamdaFO)) else False
        if (isinstance(cell, (Cons, Sonc, ConsFO, TermsPairFO, LamdaFO))
                and (untyped or getattr(cell, "unit_typed", False))
                and getattr(other, "prop", None)):
            cell.prop = other.prop
            cell.unit_typed = False
            logger.debug("Enriching cell with type %s from its command", cell.prop)
        _nested_from_quantifier(cell)
        _first_order_cells_along_spine(cell)
        _under_universal_introduction(cell)


def _under_universal_introduction(node) -> None:
    """The type of a pair, cell or universal introduction directly under a
    universal introduction ``λx. t``: Fellowship types none of them, and
    ``t`` is in no command.  It is the universal's body, ``forall x:S, B``
    giving ``B`` (the binder's own name substituted for the statement's).
    Mechanism B of tasks.org aida-referents-review-findings (decided a bug
    2026-11-25): without it a pronoun's choice written inside a universal
    argument had no statement, no witness obligation and no candidates."""
    while isinstance(node, (LamdaFO, Lamda)) and node.prop:
        try:
            quant = Prop.parse(str(node.prop).strip())
        except PropError:
            return
        if isinstance(node, Lamda):
            # an implication's introduction λh:A. t on the way down: t is B
            if not (isinstance(quant, PBin) and quant.op is BinOp.IMP):
                return
            body = quant.right
        else:
            if not (isinstance(quant, PQuant) and quant.quantifier is Quantifier.FORALL):
                return
            first, rest = quant.names[0], quant.names[1:]
            body = PQuant(quant.quantifier, rest, quant.sort, quant.body) if rest else quant.body
            if first != node.var:
                body = body.subst(first, TSym(node.var))
        inner = node.term
        if not isinstance(inner, (TermsPairFO, ConsFO, LamdaFO, Lamda)):
            return
        if inner.prop is None:
            inner.prop = str(body)
            logger.debug("Enriching %s under a universal introduction with type %s",
                         type(inner).__name__, inner.prop)
            _nested_from_quantifier(inner)
        node = inner


def _first_order_cells_along_spine(cell) -> None:
    """Type the universal instantiations further down an elimination spine.

    In ``a * t * c`` against ``A -> forall x:S, B`` the instantiation ``t * c``
    is in no command, so neither ``_cell_from_command`` nor
    ``_nested_from_quantifier`` reaches it; its type is the consequent of the
    arrow.  This walks the spine from a typed cell, carrying the type: an
    arrow ``A -> B`` passes ``B`` to the cell's context, a universal passes
    its body with the witness substituted.  It assigns a type only to a
    first-order cell whose type is unset (the renderer reads it to name the
    instantiated variable, tasks.org, aida-render-fo-terms); an ordinary
    cell is passed through, never retyped."""
    typ = str(cell.prop) if getattr(cell, "prop", None) else None
    while typ is not None and isinstance(cell, (Cons, ConsFO)):
        try:
            prop = Prop.parse(typ.strip())
        except PropError:
            return
        if isinstance(cell, Cons) and isinstance(prop, PBin) and prop.op is BinOp.IMP:
            following = prop.right
        elif (isinstance(cell, ConsFO) and isinstance(prop, PQuant)
              and prop.quantifier is Quantifier.FORALL):
            first, rest = prop.names[0], prop.names[1:]
            body = PQuant(prop.quantifier, rest, prop.sort, prop.body) if rest else prop.body
            following = body.subst(first, cell.fo_term)
        else:
            return
        cell = cell.context
        if isinstance(cell, ConsFO) and cell.prop is None:
            cell.prop = str(following)
            logger.debug("Enriching instantiation with type %s along its spine", cell.prop)
        typ = str(cell.prop) if isinstance(cell, ConsFO) else str(following)


def _nested_from_quantifier(cell) -> None:
    """The type of a pair inside a pair, ``(t, (u, v))``, or of a cell inside
    a cell, ``t * (u * e)``: Fellowship types neither, and the inner one is
    in no command. It is the outer quantified statement's body for ``t``:
    ``exists x, exists y, B`` gives the inner ``exists y, B[t/x]``, and a
    quantifier over several names ``exists x y:S, B`` the inner
    ``exists y:S, B[t/x]`` (tasks.org, aida-referents-anaphora: a pronoun
    in the inner pair needs its statement for its witness scaffold)."""
    while isinstance(cell, (TermsPairFO, ConsFO)) and cell.prop:
        inner = cell.term if isinstance(cell, TermsPairFO) else cell.context
        if type(inner) is not type(cell) or inner.prop is not None:
            return
        try:
            quant = Prop.parse(str(cell.prop).strip())
        except PropError:
            return
        if not isinstance(quant, PQuant):
            return
        witness = cell.witness if isinstance(cell, TermsPairFO) else cell.fo_term
        first, rest = quant.names[0], quant.names[1:]
        body = (PQuant(quant.quantifier, rest, quant.sort, quant.body) if rest
                else quant.body)
        inner.prop = str(body.subst(first, witness))
        logger.debug("Enriching nested %s with type %s from the enclosing one",
                     type(inner).__name__, inner.prop)
        cell = inner


class PropEnrichmentVisitor(ProofTermVisitor):
    """
    Replaces the old hack of parsing 'tt' from ID/DI name. 
    Instead, we rely on global knowledge:
      - assumption_mapping: {goal_number: proposition}
      - axiom_props: { 'r1': 'A->B', ...}
    which we can pass in the constructor.
    For example, for each Goal node, we set .prop = assumption_mapping[goal_number].
    For each ID or DI named 'r1', we set .prop = axiom_props['r1'], etc.
    Optionally, for Lamda, Cons, Mu, etc., we can set node.prop if we have enough info.
    """
    def __init__(self, axiom_props=None, assumptions=None, delegations=None, bound_vars=None, verbose: bool = False):
        self.assumptions = assumptions if assumptions else {}
        self.delegations = delegations if delegations else {}
        self.axiom_props = axiom_props if axiom_props else {}
        self.bound_vars = bound_vars if bound_vars else {}
        # First-order variables are tracked apart from bound_vars, which maps a
        # proof variable to its *proposition*.  A first-order variable has a
        # sort, not a proposition, and putting one in the same table would let
        # a name collision hand a Sort to a proof leaf.  core/ac/resolve.py
        # keeps the two namespaces separate for the same reason.
        self.fo_vars: set[str] = set()
        self.verbose = verbose
 
    def _unwrap_outer_parens(self, prop: str) -> str:
        """Drop parentheses that wrap the whole proposition.

        str.strip("()") removes characters rather than a matching pair, so it
        mangles propositions whose leading "(" is structural: "(true-A)-B"
        becomes "true-A)-B", which no longer parses.  Only strip when the
        opening parenthesis is closed by the final character.
        """
        if not isinstance(prop, str):
            return prop
        text = prop.strip()
        while text.startswith("(") and text.endswith(")"):
            depth = 0
            for index, char in enumerate(text):
                if char == "(":
                    depth += 1
                elif char == ")":
                    depth -= 1
                    if depth == 0:
                        break
            if index != len(text) - 1:
                break  # the first "(" closes early, so it is not a wrapper
            text = text[1:-1].strip()
        return text

    # -- building propositions ---------------------------------------------
    #
    # Node propositions are strings, so these parse, build and print again.
    # That is worth the round trip: parenthesisation now follows the real
    # precedence rather than a substring test for "->" or "-", which put
    # brackets around any predicate whose name happened to contain a hyphen.

    @staticmethod
    def _as_prop(text):
        """A node's proposition as a Prop, or None if it cannot be read.

        Conjunction and disjunction are outside AIDA's fragment, so a
        declaration mentioning them will not parse; callers fall back to
        string handling rather than failing.
        """
        if text is None or isinstance(text, Prop):
            return text
        try:
            return Prop.parse(text)
        except PropError:
            return None

    def _canonical(self, prop: str) -> str:
        """A declared proposition in canonical spelling.

        Subsumes dropping the parentheses Fellowship wraps a declared type in,
        and does it by understanding the proposition rather than by matching
        brackets.  Propositions outside the fragment keep the older textual
        treatment.
        """
        parsed = self._as_prop(prop)
        return str(parsed) if parsed is not None else self._unwrap_outer_parens(prop)

    def _combine(self, left: str, op: BinOp, right: str):
        left_prop, right_prop = self._as_prop(left), self._as_prop(right)
        if left_prop is None or right_prop is None:
            return None
        return str(PBin(left_prop, op, right_prop))

    def _mk_imp(self, left: str, right: str):
        return self._combine(left, BinOp.IMP, right)

    def _mk_minus(self, left: str, right: str):
        return self._combine(left, BinOp.MINUS, right)

    def _quantify(self, quantifier: Quantifier, var: str, sort, body: str):
        body_prop = self._as_prop(body)
        if body_prop is None:
            return None
        return str(PQuant(quantifier, (var,), sort, body_prop))

    # -- scope -------------------------------------------------------------

    @contextmanager
    def _bound_first_order(self, name: str):
        """Bind a first-order variable for the duration of a subtree.

        It shadows any proof variable of the same name: within the binder's
        body that name denotes an individual, not a proof, so it has no
        proposition in scope.
        """
        was_present = name in self.fo_vars
        self.fo_vars.add(name)
        try:
            yield
        finally:
            if not was_present:
                self.fo_vars.discard(name)

    @contextmanager
    def _bound(self, name: str, prop):
        """Bind a variable for the duration of a subtree.

        bound_vars used to be written and never unwound, so a binder's type
        leaked into its siblings and outlived its scope.  First-order
        variables add a second namespace, which makes that worse.
        """
        missing = object()
        previous = self.bound_vars.get(name, missing)
        self.bound_vars[name] = prop
        try:
            yield
        finally:
            if previous is missing:
                self.bound_vars.pop(name, None)
            else:
                self.bound_vars[name] = previous
    def visit_Goal(self, node: Goal):
        node = super().visit_Goal(node)
        goal_num = node.number.strip()
        if node.prop:
            return node
        else:
            if self.assumptions.get(goal_num):
                logger.debug("Enriching Goal with type %s", self.assumptions[goal_num]["prop"])
                node.prop = self.assumptions[goal_num]["prop"]
            else:
                if getattr(self, "verbose", False):
                    warnings.warn(f'Enrichment of node {node} not possible: {goal_num} not a key in {self.assumptions}')
                else:
                    logger.debug("Enrichment skipped for Goal %s: key %s not in assumptions", node, goal_num)
            return node

    def visit_Laog(self, node: Laog):
        node = super().visit_Laog(node)
        laog_num = node.number.strip()
        if node.prop:
            return node
        else:
            if self.assumptions.get(laog_num):
                p = self.assumptions[laog_num]["prop"]
                logger.debug("Enriching Laog with type %s", p)
                node.prop = p
            else:
                if getattr(self, "verbose", False):
                    warnings.warn(f'Enrichment of node {node} not possible: {laog_num} not a key in {self.assumptions}')
                else:
                    logger.debug("Enrichment skipped for Goal %s: key %s not in assumptions", node, laog_num)
            return node

    def visit_Deleg(self, node: Deleg):
        node = super().visit_Deleg(node)
        deleg_num = node.number.strip()
        if node.prop:
            return node
        else:
            if self.delegations.get(deleg_num):
                logger.debug("Enriching Deleg with type %s", self.delegations[deleg_num]["prop"])
                node.prop = self.delegations[deleg_num]["prop"]
            else:
                if getattr(self, "verbose", False):
                    warnings.warn(f'Enrichment of node {node} not possible: {deleg_num} not a key in {self.delegations}')
                else:
                    logger.debug("Enrichment skipped for Deleg %s: key %s not in delegations", node, deleg_num)
            return node
        
    def visit_Geled(self, node: Geled):
        node = super().visit_Geled(node)
        geled_num = node.number.strip()
        if node.prop:
            return node
        else:
            if self.delegations.get(geled_num):
                p = self.delegations[geled_num]["prop"]
                logger.debug("Enriching Geled with type %s", p)
                node.prop = p
            else:
                if getattr(self, "verbose", False):
                    warnings.warn(f'Enrichment of node {node} not possible: {geled_num} not a key in {self.delegations}')
                else:
                    logger.debug("Enrichment skipped for Geled %s: key %s not in delegations", node, geled_num)
            return node

        
    def visit_ID(self, node: ID):
        node = super().visit_ID(node)
        if node.name in self.fo_vars:
            # Shadowed by a first-order binder, so this name denotes an
            # individual here.  Reaching past the shadow to an outer binding or
            # to the axiom table would give it someone else's proposition.
            warnings.warn(
                f"{node.name!r} is bound as a first-order variable here, so it has "
                f"no proposition in scope"
            )
            return node
        if node.name in self.axiom_props and node.name not in self.bound_vars:
            if node.prop is None:
                node.prop = self._canonical(self.axiom_props[node.name])
                logger.debug("Enriching axiom %s with type %s", node.name, node.prop)
            else:
                logger.debug("Axiom %s already enriched with type %s", node.name, node.prop)
        elif node.name in self.bound_vars and node.prop is None:
            logger.debug("Enriching bound variable %s with type %s",
                        node.name, self.bound_vars[node.name])
            node.prop = self.bound_vars[node.name]
        elif node.prop:
            self.bound_vars[node.name] = node.prop
        elif node.name == "_F_":
            node.flag = "Falsum"
            logger.debug("Falsum flagged for instruction generation.")
        elif node.name == "_T_":
            node.flag = "Truth"
            logger.debug("Truth flagged for instruction generation.")
        else:
            warnings.warn(f'Enrichment of node {node} not possible.')
        return node

    def visit_DI(self, node: DI):
        node = super().visit_DI(node)
        if node.name in self.fo_vars:
            # Shadowed by a first-order binder, so this name denotes an
            # individual here.  Reaching past the shadow to an outer binding or
            # to the axiom table would give it someone else's proposition.
            warnings.warn(
                f"{node.name!r} is bound as a first-order variable here, so it has "
                f"no proposition in scope"
            )
            return node
        if node.name in self.axiom_props and node.name not in self.bound_vars:
            if node.prop is None:
                node.prop = self._canonical(self.axiom_props[node.name])
                logger.debug("Enriching axiom %s with type %s based on declared axiom",
                            node.name, node.prop)
            else:
                logger.debug("Axiom %s already enriched with type %s", node.name, node.prop)
        elif node.name in self.bound_vars and node.prop is None:
            logger.debug("Enriching bound variable %s with type %s based on bound variable",
                        node.name, self.bound_vars[node.name])
            node.prop = self.bound_vars[node.name]
        elif node.name == "_F_":
            node.flag = "Falsum"
            logger.debug("Falsum flagged for instruction generation.")
        elif node.name == "_T_":
            node.flag = "Truth"
            logger.debug("Truth flagged for instruction generation.")
        else:
            warnings.warn(f'Enrichment of node {node.name} not possible.')
        return node

    def visit_Lamda(self, node: Lamda):
        with self._bound(node.di.di.name, node.di.prop):
            node = super().visit_Lamda(node)
        # Optionally compute node.prop from node.di.prop + "->" + node.term.prop
        # if node.di.prop and node.term.prop exist.
        if node.prop is None and node.di.prop and node.term.prop:
            node.prop = self._mk_imp(node.di.prop, node.term.prop)
        return node

    def visit_Admal(self, node: Admal):
        # bind context variable (ID) with its declared prop
        with self._bound(node.id.id.name, node.id.prop):
            node = super().visit_Admal(node)
        if node.prop is None and node.id.prop and node.context.prop:
            # λ̄α:B.e refutes A - B, e refuting A (Fellowship's Left Minus,
            # tactics.ml: Lambda' (x, b, ...) on BProp (a, Minus, b)): the
            # body's statement minus the binder's.
            node.prop = self._mk_minus(node.context.prop, node.id.prop)
        return node

    def visit_Cons(self, node: Cons):
        node = super().visit_Cons(node)
        # Similarly, if node.term.prop and node.context.prop => node.prop = ...
        if node.prop is None and node.term.prop and node.context.prop:
            node.prop = self._mk_imp(node.term.prop, node.context.prop)
        elif (node.prop is None and node.term.prop
              and getattr(node.context, "flag", None) == "Falsum"):
            # t*_F_ refutes A -> false (Fellowship's Left Impl closed by the
            # falsum eliminator, what `tactic neg` builds to refute ~A).  Where
            # it is cut against a command, that command's spelling (~A, as
            # written) replaces this one (_cell_from_command).
            node.prop = self._mk_imp(node.term.prop, "false")
            node.unit_typed = True
        return node

    def visit_Sonc(self, node: Sonc):
        node = super().visit_Sonc(node)
        if node.prop is None and node.term.prop and node.context.prop:
            node.prop = self._mk_minus(node.term.prop, node.context.prop)
        elif (node.prop is None and node.context.prop
              and getattr(node.term, "flag", None) == "Truth"):
            # e*_T_ proves true - A (Fellowship's Right Minus with true proved
            # by its constructor, what `tactic coneg` builds to prove -A); the
            # dual of t*_F_ (visit_Cons).
            node.prop = self._mk_minus("true", node.context.prop)
            node.unit_typed = True
        return node

    # -- first-order nodes -------------------------------------------------

    def visit_LamdaFO(self, node: LamdaFO):
        """Universal introduction: the body's type, quantified over the binder."""
        with self._bound_first_order(node.var):
            node = super().visit_LamdaFO(node)
        if node.prop is None and node.term.prop:
            node.prop = self._quantify(
                Quantifier.FORALL, node.var, node.sort, node.term.prop
            )
        return node

    def visit_DestructTermsPairFO(self, node: DestructTermsPairFO):
        """Existential elimination: the dual of universal introduction."""
        with self._bound_first_order(node.var):
            node = super().visit_DestructTermsPairFO(node)
        if node.prop is None and node.context.prop:
            node.prop = self._quantify(
                Quantifier.EXISTS, node.var, node.sort, node.context.prop
            )
        return node

    def visit_ConsFO(self, node: ConsFO):
        """Universal instantiation.  Its type cannot be built from its children.

        `Cons(t,c)` has type `t.prop -> c.prop`, because an arrow is recoverable
        from its two sides.  `ConsFO(t,c)` instead consumes a `forall x:S, P`
        where `P[t/x]` is `c.prop`, and recovering `P` from the result of a
        substitution is not determined -- several `P` give the same instance.

        The proposition is therefore left unset, and the enclosing command
        takes its type from the other side, which visit_Mu and visit_Mutilde
        already do.  Nothing downstream needs it: instruction generation emits
        `elim [t]` from the witness alone.
        """
        return super().visit_ConsFO(node)

    def visit_TermsPairFO(self, node: TermsPairFO):
        """Existential introduction.  Also not recoverable from its children.

        Fellowship's printer discards this node's binder and body
        (`core.ml:449`), so unlike ConsFO the information is absent from the
        term rather than merely non-invertible.  Same consequence.
        """
        return super().visit_TermsPairFO(node)

    def visit_Mu(self, node: Mu):
        with self._bound(node.id.name, node.prop):
            node = super().visit_Mu(node)
        _cell_from_command(node)
        node.contr = node.term.prop if node.term.prop else node.context.prop if node.context.prop else None
        return node

    def visit_Mutilde(self, node: Mutilde):
        with self._bound(node.di.name, node.prop):
            node = super().visit_Mutilde(node)
        _cell_from_command(node)
        node.contr = node.term.prop if node.term.prop else node.context.prop if node.context.prop else None
        return node
