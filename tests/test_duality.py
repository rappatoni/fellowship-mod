"""The dualizer (core/ac/duality.py) and the mirror rendering it certifies
(pres/mirror.py).

1. Propositions.  A* is classically equivalent to the negation of A with
   every atom negated (checked by truth tables on random propositions), so
   A is valid exactly when A* is contradictory; and * is an involution.
2. Proof terms.  The dual of a proof of A is a refutation of A*: each proof
   below replays through Fellowship as a theorem of A, and its dual as an
   antitheorem of A* (the type oracle, core/dc/typecheck.py).
3. The mirror rendering.  A term's rendering, mirrored, is exactly the
   rendering of its dual context, and the other way round - for the proofs
   below, their duals, and random syntax trees.
"""

import itertools
import random

import pytest

from core.ac.ast import (
    DI,
    ID,
    Admal,
    Cons,
    Deleg,
    Geled,
    Goal,
    Hyp,
    Lamda,
    Laog,
    Mu,
    Mutilde,
    Pyh,
    Sonc,
)
from core.ac.duality import dual_prop, dual_term, dual_text
from core.ac.prop import BinOp, PBin, PFalse, Prop, PSym, PTrue
from core.ac.syntax import parse_proof_term
from core.dc.typecheck import typecheck
from pres.mirror import mirror_tokens, node_tokens, render, typed_tokens
from wrap.cli import setup_prover

ATOMS = ("P", "Q", "R")


# -- 1. propositions --------------------------------------------------------------

def _random_prop(rng: random.Random, depth: int) -> Prop:
    if depth == 0 or rng.random() < 0.25:
        choice = rng.random()
        if choice < 0.1:
            return PTrue()
        if choice < 0.2:
            return PFalse()
        return PSym(rng.choice(ATOMS))
    op = rng.choice((BinOp.IMP, BinOp.MINUS))
    return PBin(_random_prop(rng, depth - 1), op, _random_prop(rng, depth - 1))


def _value(prop: Prop, valuation: dict) -> bool:
    if isinstance(prop, PTrue):
        return True
    if isinstance(prop, PFalse):
        return False
    if isinstance(prop, PSym):
        return valuation[prop.name]
    left, right = _value(prop.left, valuation), _value(prop.right, valuation)
    return (not left or right) if prop.op is BinOp.IMP else (left and not right)


RANDOM_PROPS = [_random_prop(random.Random(seed), 4) for seed in range(300)]


def test_the_examples():
    assert str(dual_prop(Prop.parse("A->A"))) == "A-A"
    assert str(dual_prop(Prop.parse("((P->Q)->P)->P"))) == "P-(P-(Q-P))"
    assert str(dual_prop(Prop.parse("A-B->C"))) == "(C-B)->A"   # A-(B->C) in AIDA's precedence


@pytest.mark.parametrize("prop", RANDOM_PROPS, ids=str)
def test_the_dual_is_the_negation_with_negated_atoms(prop):
    """A* <-> ~A[p := ~p] under every valuation: A is valid iff A* is
    contradictory, so a proof of A and a refutation of A* exist together."""
    dual = dual_prop(prop)
    for values in itertools.product((False, True), repeat=len(ATOMS)):
        valuation = dict(zip(ATOMS, values))
        negated = {atom: not value for atom, value in valuation.items()}
        assert _value(dual, valuation) == (not _value(prop, negated))


@pytest.mark.parametrize("prop", RANDOM_PROPS, ids=str)
def test_the_dual_is_an_involution(prop):
    assert str(dual_prop(dual_prop(prop))) == str(prop)


# -- 2. proof terms ----------------------------------------------------------------

#: (proposition, a proof of it).  Each is first checked to be a proof.
PROOFS = [
    ("A->A", "λx:A.μa:A.<x:A||a:A>"),
    ("((P->Q)->P)->P", "λf:(P->Q)->P.μa:P.<f:(P->Q)->P||(λx:P.μb:Q.<x:P||a:P>)*a:P>"),
    ("(A->B)->A->B", "λf:A->B.λx:A.μa:B.<f:A->B||x:A*a:B>"),
    ("A->B->A", "λx:A.λy:B.μa:A.<x:A||a:A>"),
    ("(A-B)->A", "λp:A-B.μa:A.<p:A-B||λb:B.a:A>"),
    ("(B-B)->false", "λp:B-B.μa:false.<p:B-B||λb:B.μ'y:B.<y:B||b:B>>"),
    ("false->A", "λp:false.μa:A.<p:false||_F_>"),
    ("((A->B)->C)->B->C", "λf:(A->B)->C.λb:B.μa:C.<f:(A->B)->C||(λx:A.b:B)*a:C>"),
]

#: Proofs whose replay through Fellowship fails for reasons of AIDA's
#: tooling around the constants, not of duality (tasks.org,
#: aida-replay-constants): they are checked for the involution and the
#: mirror image only.
#: - A->(A-false): the dual has the stack _T_*x, which the resolver reads
#:   as an undeclared first-order function _T_ applied to x;
#: - (B->false)->A->(A-B): for μ̃y:B.<n||y*_F_> the tactic generator emits
#:   `cut (B -> false) y`, so the original proof fails already.
SYNTAX_ONLY = [
    ("A->(A-false)", "λx:A.(_F_*x:A)"),
    ("(B->false)->A->(A-B)", "λn:B->false.λx:A.((μ'y:B.<n:B->false||y:B*_F_>)*x:A)"),
]


def _theorem(prop: str, proof: str):
    """The proof as Fellowship holds a theorem: μthesis:A.<proof||thesis>."""
    return parse_proof_term(f"μthesis:{prop}.<{proof}||thesis:{prop}>", category="term")


@pytest.fixture(scope="module")
def prover():
    prover = setup_prover()
    prover.send_command("lk.")
    prover.send_command("declare A, B, C, P, Q : bool.")
    yield prover
    prover.close()


@pytest.mark.parametrize("prop, proof", PROOFS)
def test_the_dual_of_a_proof_is_a_refutation_of_the_dual(prover, prop, proof):
    term = _theorem(prop, proof)
    typecheck(prover, term, "original", prop, False)
    dual = dual_term(term)
    assert isinstance(dual, Mutilde)
    typecheck(prover, dual, "dual", dual_text(prop), True)


@pytest.mark.parametrize("prop, proof", PROOFS + SYNTAX_ONLY)
def test_the_dual_of_a_term_is_an_involution(prop, proof):
    term = _theorem(prop, proof)
    assert node_tokens(dual_term(dual_term(term))) == node_tokens(term)


# -- 3. the mirror rendering ---------------------------------------------------------

def test_the_examples_render_as_mirror_images():
    term = parse_proof_term("λx:A.μa:A.<x:A||a:A>", category="term")
    assert render(term, "A->A") == "λx:A.μa:A.<x||a>:A->A"
    assert render(dual_term(term), "A-A") == "A-A:<a||x>.A:aμ.A:xλ"
    peirce = parse_proof_term(dict(PROOFS[:2])["((P->Q)->P)->P"], category="term")
    assert render(dual_term(peirce), "P-(P-(Q-P))") == \
        "P-(P-(Q-P)):<(<a||x>.Q:bμ.P:xλ)*a||f>.P:aμ.P-(Q-P):fλ"


@pytest.mark.parametrize("prop, proof", PROOFS + SYNTAX_ONLY)
def test_a_proof_and_its_dual_are_mirror_images(prop, proof):
    for term, typed in ((parse_proof_term(proof, category="term"), prop), (_theorem(prop, proof), prop)):
        dual = dual_term(term)
        assert mirror_tokens(typed_tokens(term, typed)) == typed_tokens(dual, dual_text(typed))
        assert mirror_tokens(typed_tokens(dual, dual_text(typed))) == typed_tokens(term, typed)


def _random_node(rng: random.Random, depth: int, context: bool):
    """A random syntax tree of the given kind - not necessarily well
    typed: the mirror image does not depend on typing."""
    names = ("x", "y", "a", "b")

    def prop():
        return str(_random_prop(rng, 2))

    if depth == 0 or rng.random() < 0.2:
        leaf = rng.randrange(4)
        if context:
            return [ID(rng.choice(names)), Laog(rng.randrange(1, 9)), Geled(rng.randrange(1, 9)), ID("_F_")][leaf]
        return [DI(rng.choice(names)), Goal(rng.randrange(1, 9)), Deleg(rng.randrange(1, 9)), DI("_T_")][leaf]
    kind = rng.randrange(3)
    if context:
        if kind == 0:
            return Admal(Pyh(ID(rng.choice(names)), prop()), _random_node(rng, depth - 1, True))
        if kind == 1:
            return Mutilde(DI(rng.choice(names)), prop(), _random_node(rng, depth - 1, False),
                           _random_node(rng, depth - 1, True))
        return Cons(_random_node(rng, depth - 1, False), _random_node(rng, depth - 1, True))
    if kind == 0:
        return Lamda(Hyp(DI(rng.choice(names)), prop()), _random_node(rng, depth - 1, False))
    if kind == 1:
        return Mu(ID(rng.choice(names)), prop(), _random_node(rng, depth - 1, False),
                  _random_node(rng, depth - 1, True))
    return Sonc(_random_node(rng, depth - 1, True), _random_node(rng, depth - 1, False))


@pytest.mark.parametrize("seed", range(400))
def test_random_trees_and_their_duals_are_mirror_images(seed):
    rng = random.Random(seed)
    node = _random_node(rng, 5, context=bool(seed % 2))
    assert mirror_tokens(node_tokens(node)) == node_tokens(dual_term(node))
