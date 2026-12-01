from copy import deepcopy
import collections
from core.comp.visitor import ProofTermVisitor
from core.comp.reduce import _var_occurs
from core.ac.ast import (
    ProofTerm, Mu, Mutilde, Lamda, Admal, Cons, Sonc, Goal, Laog, Deleg, Geled, ID, DI,
    LamdaFO, ConsFO, TermsPairFO, DestructTermsPairFO,
)
from core.ac.prop import term_to_command
from core.ac.prop_render import prop_to_command
from pres.gen import ProofTermGenerationVisitor

# Normalize logical symbols to the prover's ASCII syntax
ASCII_REPLACEMENTS = {
    '⊥': 'false',
    '¬': '~',
    '→': '->',
    '∧': '/\\',
    '∨': '\\/',
}
def to_ascii_logic(s: str) -> str:
    for k, v in ASCII_REPLACEMENTS.items():
        s = s.replace(k, v)
    return s

def fn(negated_prop: str):
    return negated_prop.replace("¬", "~")

class InstructionsGenerationVisitor(ProofTermVisitor):  # TODO: make purely functional later
    def __init__(self):
        self.instructions = collections.deque('')
        self._wrapper = None             # the root, when `theorem` itself builds it

    @staticmethod
    def _is_root_wrapper(node) -> bool:
        """``μx.<t||x>`` (dually ``μ'x.<x||e>``) with x not free in t: what
        `theorem` builds, no step of a proof.  A proof cannot name that
        binder (`axiom thesis.` is refused), so the shape decides, at the
        root only; a binder's name means nothing.  A root whose binder is
        used inside is a real cut."""
        if isinstance(node, Mu) and isinstance(node.context, ID) and node.context.name == node.id.name:
            return not _var_occurs(node.id.name, node.term)
        if isinstance(node, Mutilde) and isinstance(node.term, DI) and node.term.name == node.di.name:
            return not _var_occurs(node.di.name, node.context)
        return False

    def _node_pres(self, n: ProofTerm) -> str:
        c = deepcopy(n)
        c = ProofTermGenerationVisitor().visit(c)
        return getattr(c, "pres", repr(c))

    def return_instructions(self, proofterm):
        self.instructions.clear()
        self._wrapper = proofterm if self._is_root_wrapper(proofterm) else None
        self.visit(proofterm)
        # Ensure ASCII-only syntax and no trailing dot (execute() appends '.')
        sanitized = []
        for instr in self.instructions:
            s = instr.strip()
            if s.endswith('.'):
                s = s[:-1].strip()
            s = to_ascii_logic(s)
            sanitized.append(s)
        # A trailing `next` can never do useful work: it exists to move the
        # prover to the goal the following instructions address, and nothing
        # follows.  When the last open site is also the last goal, Fellowship
        # refuses it ("There is only one goal, impossible to switch"), so
        # drop it here rather than let Argument.execute swallow the error
        # (tasks.org, aida-trailing-next-warning).
        if sanitized and sanitized[-1] == "next":
            sanitized.pop()
        self.instructions = collections.deque(sanitized)
        return self.instructions

    def visit_Mu(self, node: Mu):
        if node is self._wrapper:
            self.visit(node.term)
            return node
        # Default traversal and instruction
        node = super().visit_Mu(node)
        if node.contr:
            self.instructions.appendleft(f"cut ({prop_to_command(fn(node.contr))}) {node.id.name}.")
            return node
        raise Exception(f"Could not identify cut proposition for Mu node {self._node_pres(node)}")

    def visit_Mutilde(self, node: Mutilde):
        if node is self._wrapper:
            self.visit(node.context)
            return node
        node = super().visit_Mutilde(node)
        if node.contr:
            self.instructions.appendleft(f"cut ({prop_to_command(fn(node.contr))}) {node.di.name}.")
            return node
        raise Exception(f"Could not identify cut proposition for Mutilde node {self._node_pres(node)}")

    def visit_Lamda(self, node: Lamda):
        node = super().visit_Lamda(node)
        name = getattr(getattr(node, "di", None), "di", None)
        name = getattr(name, "name", None)
        if name:
            self.instructions.appendleft(f'elim {name}.')
        else:
            raise Exception(f"Missing hypothesis name for Lamda node {self._node_pres(node)}")
        return node

    def visit_Admal(self, node: Admal):
        # Mirror Lamda: emit named elim for context lambda
        node = super().visit_Admal(node)
        name = getattr(getattr(node, "id", None), "id", None)
        name = getattr(name, "name", None)
        if name:
            self.instructions.appendleft(f'elim {name}.')
        else:
            raise Exception(f"Missing variable name for Admal node {self._node_pres(node)}")
        return node

    def visit_Cons(self, node: Cons):
        node = super().visit_Cons(node)
        self.instructions.appendleft(f'elim.')
        return node

    def visit_Sonc(self, node: Sonc):
        # Mirror Cons: emit plain elim for context*term
        node = super().visit_Sonc(node)
        self.instructions.appendleft('elim.')
        return node

    # -- first-order eliminations ------------------------------------------
    #
    # Each first-order node came from one `elim` (tactics.ml:502-607).  The two
    # that bind a variable name it; the two that supply a witness bracket it.
    #
    # The bracketing is not cosmetic.  Fellowship *prints* a first-order term
    # juxtaposed -- `Even O`, `S (S O)` -- but only *accepts* it bracketed, so
    # the witness has to be re-serialised on the way back out.

    def visit_LamdaFO(self, node: LamdaFO):
        """Universal introduction: `elim` naming the fresh eigenvariable."""
        node = super().visit_LamdaFO(node)
        self.instructions.appendleft(f'elim {node.var}.')
        return node

    def visit_DestructTermsPairFO(self, node: DestructTermsPairFO):
        """Existential elimination: likewise names its variable."""
        node = super().visit_DestructTermsPairFO(node)
        self.instructions.appendleft(f'elim {node.var}.')
        return node

    def visit_ConsFO(self, node: ConsFO):
        """Universal instantiation: `elim [t]` with the witness."""
        node = super().visit_ConsFO(node)
        self.instructions.appendleft(f'elim {term_to_command(node.fo_term)}.')
        return node

    def visit_TermsPairFO(self, node: TermsPairFO):
        """Existential introduction: also `elim [t]`, with the witness."""
        node = super().visit_TermsPairFO(node)
        self.instructions.appendleft(f'elim {term_to_command(node.witness)}.')
        return node

    def visit_Goal(self, node: Goal):
        node = super().visit_Goal(node)
        self.instructions.appendleft(f'next.')
        return node

    def visit_Laog(self, node: Laog):
        node = super().visit_Laog(node)
        self.instructions.appendleft(f'next.')
        return node

    def visit_Deleg(self, node: Deleg):
        node = super().visit_Deleg(node)
        self.instructions.appendleft(f'next.')
        self.instructions.appendleft(f'by default.')
        return node

    def visit_Geled(self, node: Geled):
        node = super().visit_Geled(node)
        self.instructions.appendleft(f'next.')
        self.instructions.appendleft(f'by default.')
        return node
    

    def _emit_unit_elim(self, node) -> None:
        # Discharge the ⊥ or ⊤ closing an application chain.  appendleft, not
        # append: instructions are built right-to-left, and visit_Cons reaches
        # the context before the term, so this lands immediately after the
        # chain's own commands rather than at the end of the whole replay.
        # Every one needs its elim: Fellowship never sees a primitive
        # negation, whose elimination used to consume the falsum in the same
        # step (tasks.org, aida-derived-negation).
        self.instructions.appendleft('elim.')

    def visit_ID(self, node: ID):
        node = super().visit_ID(node)
        if node.name:
            if node.flag in ("Falsum", "Truth"):
                self._emit_unit_elim(node)
                return node
            elif getattr(node, "cites", None):
                # A citation regenerates as one (core/dc/cite.py).
                self.instructions.appendleft(f'cite {node.cites}.')
            else:
                self.instructions.appendleft(f'moxia {node.name}.')
        else:
            raise Exception(f"Axiom name missing for ID node {self._node_pres(node)}")
        return node

    def visit_DI(self, node: DI):
        node = super().visit_DI(node)
        if node.name:
            if node.flag in ("Falsum", "Truth"):
                self._emit_unit_elim(node)
                return node
            elif getattr(node, "cites", None):
                # A citation regenerates as one (core/dc/cite.py).
                self.instructions.appendleft(f'cite {node.cites}.')
            else:
                self.instructions.appendleft(f'axiom {node.name}.')
        else:
            raise Exception(f"Axiom name missing for DI node {self._node_pres(node)}")
        return node

    def visit_unhandled(self, node):
        raise Exception(f"Unhandled node type: {type(node).__name__} {self._node_pres(node)}")
