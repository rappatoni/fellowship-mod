"""The dualizer (core/ac/duality.py) and the mirror rendering it certifies
(pres/mirror.py).

1. Propositions.  A* is classically equivalent to the negation of A with
   every atom negated (checked by truth tables on random propositions), so
   A is valid exactly when A* is contradictory; and * is an involution.
   Negation ~A (A -> false) and co-negation -A (true - A), the wrapper's
   derived connectives, are each other's duals (tasks.org,
   aida-derived-negation); Fellowship checks their proofs elaborated.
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
    ConsFO,
    Deleg,
    DestructTermsPairFO,
    Geled,
    Goal,
    Hyp,
    Lamda,
    LamdaFO,
    Laog,
    Mu,
    Mutilde,
    Pyh,
    Sonc,
    TermsPairFO,
)
from core.ac.duality import dual_prop, dual_term, dual_text
from core.ac.prop import (
    BinOp,
    PApp,
    PBin,
    PCoNeg,
    PFalse,
    PNeg,
    PQuant,
    Prop,
    PSym,
    PTrue,
    Quantifier,
    SSym,
    TSym,
)
from core.ac.resolve import resolve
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


def _random_derived_prop(rng: random.Random, depth: int) -> Prop:
    """Like _random_prop, with negation and co-negation among the
    connectives."""
    if depth == 0 or rng.random() < 0.25:
        choice = rng.random()
        if choice < 0.1:
            return PTrue()
        if choice < 0.2:
            return PFalse()
        return PSym(rng.choice(ATOMS))
    choice = rng.random()
    if choice < 0.2:
        return PNeg(_random_derived_prop(rng, depth - 1))
    if choice < 0.4:
        return PCoNeg(_random_derived_prop(rng, depth - 1))
    op = rng.choice((BinOp.IMP, BinOp.MINUS))
    return PBin(_random_derived_prop(rng, depth - 1), op, _random_derived_prop(rng, depth - 1))


def _value(prop: Prop, valuation: dict) -> bool:
    if isinstance(prop, PTrue):
        return True
    if isinstance(prop, PFalse):
        return False
    if isinstance(prop, PSym):
        return valuation[prop.name]
    if isinstance(prop, PNeg):                       # A -> false
        return not _value(prop.body, valuation)
    if isinstance(prop, PCoNeg):                     # true - A
        return not _value(prop.body, valuation)
    left, right = _value(prop.left, valuation), _value(prop.right, valuation)
    return (not left or right) if prop.op is BinOp.IMP else (left and not right)


RANDOM_PROPS = [_random_prop(random.Random(seed), 4) for seed in range(300)]
RANDOM_DERIVED_PROPS = [_random_derived_prop(random.Random(seed), 4) for seed in range(300, 450)]


def test_the_examples():
    assert str(dual_prop(Prop.parse("A->A"))) == "A-A"
    assert str(dual_prop(Prop.parse("((P->Q)->P)->P"))) == "P-(P-(Q-P))"
    assert str(dual_prop(Prop.parse("A-B->C"))) == "(C-B)->A"   # A-(B->C) in AIDA's precedence
    assert str(dual_prop(Prop.parse("~A"))) == "-A"
    assert str(dual_prop(Prop.parse("-A"))) == "~A"
    assert str(dual_prop(Prop.parse("~A->B"))) == "B--A"         # B - (-A)
    # the dual of a derived connective is the dual of its definition, elaborated
    from core.ac.derived import elaborate
    for text in ("~A", "-A", "~(A-B)", "-~A"):
        prop = Prop.parse(text)
        assert elaborate(dual_prop(prop)) == dual_prop(elaborate(prop))


@pytest.mark.parametrize("prop", RANDOM_PROPS + RANDOM_DERIVED_PROPS, ids=str)
def test_the_dual_is_the_negation_with_negated_atoms(prop):
    """A* <-> ~A[p := ~p] under every valuation: A is valid iff A* is
    contradictory, so a proof of A and a refutation of A* exist together."""
    dual = dual_prop(prop)
    for values in itertools.product((False, True), repeat=len(ATOMS)):
        valuation = dict(zip(ATOMS, values))
        negated = {atom: not value for atom, value in valuation.items()}
        assert _value(dual, valuation) == (not _value(prop, negated))


@pytest.mark.parametrize("prop", RANDOM_PROPS + RANDOM_DERIVED_PROPS, ids=str)
def test_the_dual_is_an_involution(prop):
    assert str(dual_prop(dual_prop(prop))) == str(prop)


@pytest.mark.parametrize("prop", RANDOM_DERIVED_PROPS, ids=str)
def test_the_dual_commutes_with_elaboration(prop):
    """(A*) elaborated is (A elaborated)*: ~A and -A are duals because
    their definitions A -> false and true - A are."""
    from core.ac.derived import elaborate
    assert elaborate(dual_prop(prop)) == dual_prop(elaborate(prop))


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
    # the constants in a stack: _T_*x in the dual (aida-replay-constants)
    ("A->(A-false)", "λx:A.(_F_*x:A)"),
    ("(B->false)->A->(A-B)", "λn:B->false.λx:A.((μ'y:B.<n:B->false||y:B*_F_>)*x:A)"),
    # negation and co-negation, the wrapper's derived connectives: their
    # proofs are those of their definitions, A -> false and true - A, in the
    # shapes `tactic neg` and `tactic coneg` build
    ("A->~~A", "λx:A.λf:~A.μz:false.<f:~A||x:A*_F_>"),
    ("~~A->A", "λf:~~A.μa:A.<f:~~A||(λx:A.μz:false.<x:A||a:A>)*_F_>"),
    ("~A->-A", "λn:~A.((μ'y:A.<n:~A||y:A*_F_>)*_T_)"),
    ("-A->~A", "λp:-A.λx:A.μz:false.<p:-A||λb:A.μ'w:true.<x:A||b:A>>"),
    ("~(A-A)", "λp:A-A.μz:false.<p:A-A||λb:A.μ'y:A.<y:A||b:A>>"),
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


@pytest.mark.parametrize("prop, proof", PROOFS)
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


@pytest.mark.parametrize("prop, proof", PROOFS)
def test_a_proof_and_its_dual_are_mirror_images(prop, proof):
    for term, typed in ((parse_proof_term(proof, category="term"), prop), (_theorem(prop, proof), prop)):
        dual = dual_term(term)
        assert mirror_tokens(typed_tokens(term, typed)) == typed_tokens(dual, dual_text(typed))
        assert mirror_tokens(typed_tokens(dual, dual_text(typed))) == typed_tokens(term, typed)


def _random_node(rng: random.Random, depth: int, context: bool, derived: bool = False):
    """A random syntax tree of the given kind - not necessarily well
    typed: the mirror image does not depend on typing."""
    names = ("x", "y", "a", "b")

    def prop():
        return str((_random_derived_prop if derived else _random_prop)(rng, 2))

    if depth == 0 or rng.random() < 0.2:
        leaf = rng.randrange(4)
        if context:
            return [ID(rng.choice(names)), Laog(rng.randrange(1, 9)), Geled(rng.randrange(1, 9)), ID("_F_")][leaf]
        return [DI(rng.choice(names)), Goal(rng.randrange(1, 9)), Deleg(rng.randrange(1, 9)), DI("_T_")][leaf]
    kind = rng.randrange(3)
    if context:
        if kind == 0:
            return Admal(Pyh(ID(rng.choice(names)), prop()), _random_node(rng, depth - 1, True, derived))
        if kind == 1:
            return Mutilde(DI(rng.choice(names)), prop(), _random_node(rng, depth - 1, False, derived),
                           _random_node(rng, depth - 1, True, derived))
        return Cons(_random_node(rng, depth - 1, False, derived), _random_node(rng, depth - 1, True, derived))
    if kind == 0:
        return Lamda(Hyp(DI(rng.choice(names)), prop()), _random_node(rng, depth - 1, False, derived))
    if kind == 1:
        return Mu(ID(rng.choice(names)), prop(), _random_node(rng, depth - 1, False, derived),
                  _random_node(rng, depth - 1, True, derived))
    return Sonc(_random_node(rng, depth - 1, True, derived), _random_node(rng, depth - 1, False, derived))


@pytest.mark.parametrize("seed", range(400))
def test_random_trees_and_their_duals_are_mirror_images(seed):
    rng = random.Random(seed)
    node = _random_node(rng, 5, context=bool(seed % 2))
    assert mirror_tokens(node_tokens(node)) == node_tokens(dual_term(node))


@pytest.mark.parametrize("seed", range(400, 550))
def test_random_trees_with_derived_connectives_are_mirror_images(seed):
    """As above, with ~ and - in the binders' propositions."""
    rng = random.Random(seed)
    node = _random_node(rng, 5, context=bool(seed % 2), derived=True)
    assert mirror_tokens(node_tokens(node)) == node_tokens(dual_term(node))


# -- 4. first order -------------------------------------------------------------------


FO_DECLARATIONS = ("declare S : type.", "declare c : S.", "declare P, Q : S -> bool.")


def _random_fo_prop(rng: random.Random, depth: int, bound: tuple) -> Prop:
    """Unary P and Q over the sort S, the constant c and bound variables."""
    if depth == 0 or rng.random() < 0.2:
        if rng.random() < 0.1:
            return rng.choice((PTrue(), PFalse()))
        return PApp(PSym(rng.choice(("P", "Q"))), TSym(rng.choice(bound + ("c",))))
    if rng.random() < 0.35:
        name = f"x{len(bound)}"
        return PQuant(rng.choice((Quantifier.FORALL, Quantifier.EXISTS)), (name,), SSym("S"),
                      _random_fo_prop(rng, depth - 1, bound + (name,)))
    return PBin(_random_fo_prop(rng, depth - 1, bound), rng.choice((BinOp.IMP, BinOp.MINUS)),
                _random_fo_prop(rng, depth - 1, bound))


def _random_fo_derived_prop(rng: random.Random, depth: int, bound: tuple) -> Prop:
    """Like _random_fo_prop, with negation and co-negation."""
    if depth > 0 and rng.random() < 0.3:
        cls = rng.choice((PNeg, PCoNeg))
        return cls(_random_fo_derived_prop(rng, depth - 1, bound))
    if depth == 0 or rng.random() < 0.2:
        if rng.random() < 0.1:
            return rng.choice((PTrue(), PFalse()))
        return PApp(PSym(rng.choice(("P", "Q"))), TSym(rng.choice(bound + ("c",))))
    if rng.random() < 0.35:
        name = f"x{len(bound)}"
        return PQuant(rng.choice((Quantifier.FORALL, Quantifier.EXISTS)), (name,), SSym("S"),
                      _random_fo_derived_prop(rng, depth - 1, bound + (name,)))
    return PBin(_random_fo_derived_prop(rng, depth - 1, bound), rng.choice((BinOp.IMP, BinOp.MINUS)),
                _random_fo_derived_prop(rng, depth - 1, bound))


def _fo_value(prop: Prop, domain, model: dict, env: dict) -> bool:
    if isinstance(prop, PTrue):
        return True
    if isinstance(prop, PFalse):
        return False
    if isinstance(prop, (PNeg, PCoNeg)):            # A -> false, true - A
        return not _fo_value(prop.body, domain, model, env)
    if isinstance(prop, PApp):
        name = str(prop.arg)
        return (prop.pred.name, env.get(name, model["c"])) in model["true"]
    if isinstance(prop, PQuant):
        values = (_fo_value(prop.body, domain, model, {**env, prop.names[0]: d}) for d in domain)
        return all(values) if prop.quantifier is Quantifier.FORALL else any(values)
    left = _fo_value(prop.left, domain, model, env)
    right = _fo_value(prop.right, domain, model, env)
    return (not left or right) if prop.op is BinOp.IMP else (left and not right)


def _models():
    """Every interpretation of P, Q and c over domains of one and two elements."""
    for size in (1, 2):
        domain = tuple(range(size))
        atoms = [(p, d) for p in ("P", "Q") for d in domain]
        for bits in itertools.product((False, True), repeat=len(atoms)):
            true = {atom for atom, bit in zip(atoms, bits) if bit}
            for c in domain:
                yield domain, {"true": true, "c": c}


MODELS = list(_models())
RANDOM_FO_PROPS = [_random_fo_prop(random.Random(1000 + seed), 4, ()) for seed in range(150)]
RANDOM_FO_DERIVED_PROPS = [_random_fo_derived_prop(random.Random(2000 + seed), 4, ())
                           for seed in range(100)]


@pytest.mark.parametrize("prop", RANDOM_FO_PROPS + RANDOM_FO_DERIVED_PROPS, ids=str)
def test_the_first_order_dual_is_the_negation_with_negated_atoms(prop):
    """A* <-> ~A[p := ~p] in every model over domains of one and two
    elements (negating an atom: complementing its extension)."""
    dual = dual_prop(prop)
    assert str(dual_prop(dual)) == str(prop)
    for domain, model in MODELS:
        atoms = {(p, d) for p in ("P", "Q") for d in domain}
        negated = {"true": atoms - model["true"], "c": model["c"]}
        assert _fo_value(dual, domain, model, {}) == (not _fo_value(prop, domain, negated, {}))


#: (proposition, a proof of it), first order: the four constructors.
FO_PROOFS = [
    ("(forall x:S, P x) -> P c",            # forall elimination
     "λh:(forall x:S,P x).μa:P c.<h:(forall x:S,P x)||c*a:P c>"),
    ("P c -> (exists x:S, P x)",              # exists introduction
     "λh:P c.(c,h:P c)"),
    ("(forall x:S, P x -> Q x) -> (forall x:S, P x) -> (forall x:S, Q x)",   # forall introduction
     ("λf:(forall x:S,P x->Q x).λg:(forall x:S,P x).λx:S.μa:Q x.<f:(forall x:S,P x->Q x)||"
      "x*((μb:P x.<g:(forall x:S,P x)||x*b:P x>)*a:Q x)>")),
    ("(exists x:S, P x) -> (exists x:S, P x)",   # exists elimination
     ("λh:(exists x:S,P x).μa:(exists x:S,P x).<h:(exists x:S,P x)||"
      "(x:S).μ'p:P x.<(x,p:P x)||a:(exists x:S,P x)>>")),
    ("(exists x:S, P x - Q x) -> (exists x:S, P x)",
     ("λh:(exists x:S,P x-Q x).μa:(exists x:S,P x).<h:(exists x:S,P x-Q x)||"
      "(x:S).λq:Q x.μ'p:P x.<(x,p:P x)||a:(exists x:S,P x)>>")),
]


@pytest.fixture(scope="module")
def fo_prover():
    prover = setup_prover()
    prover.send_command("lk.")
    for declaration in FO_DECLARATIONS:
        prover.send_command(declaration)
    yield prover
    prover.close()


def _fo_theorem(prover, prop: str, proof: str):
    term = parse_proof_term(f"μthesis:({prop}).<{proof}||thesis:({prop})>", category="term")
    return resolve(term, prover.declarations)


@pytest.mark.parametrize("prop, proof", FO_PROOFS)
def test_the_dual_of_a_first_order_proof_is_a_refutation_of_the_dual(fo_prover, prop, proof):
    term = _fo_theorem(fo_prover, prop, proof)
    assert any(isinstance(n, (LamdaFO, ConsFO, TermsPairFO, DestructTermsPairFO))
               for n in _nodes(term))
    typecheck(fo_prover, term, "original", prop, False)
    typecheck(fo_prover, dual_term(term), "dual", dual_text(prop), True)


@pytest.mark.parametrize("prop, proof", FO_PROOFS)
def test_a_first_order_proof_and_its_dual_are_mirror_images(fo_prover, prop, proof):
    term = _fo_theorem(fo_prover, prop, proof)
    dual = dual_term(term)
    assert mirror_tokens(typed_tokens(term, prop)) == typed_tokens(dual, dual_text(prop))
    assert node_tokens(dual_term(dual)) == node_tokens(term)


def _nodes(node):
    yield node
    for slot in ("term", "context"):
        child = getattr(node, slot, None)
        if child is not None and not isinstance(child, str):
            yield from _nodes(child)


def _random_fo_node(rng: random.Random, depth: int, context: bool):
    """A random syntax tree with the first-order constructors as well."""
    if depth > 0 and rng.random() < 0.35:
        if context:
            if rng.random() < 0.5:
                return DestructTermsPairFO("x", SSym("S"), _random_fo_node(rng, depth - 1, True))
            return ConsFO(TSym(rng.choice(("c", "x"))), _random_fo_node(rng, depth - 1, True))
        if rng.random() < 0.5:
            return LamdaFO("x", SSym("S"), _random_fo_node(rng, depth - 1, False))
        return TermsPairFO(TSym(rng.choice(("c", "x"))), _random_fo_node(rng, depth - 1, False))
    node = _random_node(rng, 0 if depth == 0 else 1, context)
    for slot in ("term", "context"):
        child = getattr(node, slot, None)
        if child is not None and depth > 0:
            setattr(node, slot, _random_fo_node(rng, depth - 1, slot == "context"))
    return node


@pytest.mark.parametrize("seed", range(300))
def test_random_first_order_trees_and_their_duals_are_mirror_images(seed):
    rng = random.Random(5000 + seed)
    node = _random_fo_node(rng, 5, context=bool(seed % 2))
    assert mirror_tokens(node_tokens(node)) == node_tokens(dual_term(node))
    assert node_tokens(dual_term(dual_term(node))) == node_tokens(node)
