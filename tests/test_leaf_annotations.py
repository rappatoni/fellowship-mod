"""A variable leaf's annotation is checked against what it names and a wrong one refused
(kernel/DIVERGENCES.org D-03, decided by the author 2026-12-09, kernel/PLAN.md item 37)."""
import pytest

from core.ac.ast import DI, ID, Hyp, Lamda
from core.ac.signature import Declaration
from core.dc.typecheck import TypeCheckFailed, leaf_annotation_mismatch, typecheck


def lam(x, a, body):
    return Lamda(Hyp(DI(x), a), body)


def test_a_right_annotation_passes():
    assert leaf_annotation_mismatch(lam("x", "A", DI("x", "A"))) is None


def test_a_wrong_annotation_on_a_bound_leaf_is_found():
    assert leaf_annotation_mismatch(lam("x", "A", DI("x", "B"))) == ("x", "B", "A")


def test_annotations_compare_up_to_bound_names_and_spelling():
    assert leaf_annotation_mismatch(lam("x", "forall y:N, P y", DI("x", "forall z:N, P z"))) is None
    assert leaf_annotation_mismatch(lam("x", "~A", DI("x", "A -> false"))) is None


def test_a_free_leaf_is_compared_with_its_declaration():
    decls = {"ax": Declaration("A", "prop"), "d": Declaration("B", "moxia")}
    assert leaf_annotation_mismatch(DI("ax", "B"), decls) == ("ax", "B", "A")
    assert leaf_annotation_mismatch(ID("d", "A"), decls) == ("d", "A", "B")
    assert leaf_annotation_mismatch(DI("ax", "A"), decls) is None
    assert leaf_annotation_mismatch(DI("ax"), decls) is None          # no annotation: nothing to check


def test_the_innermost_binder_counts():
    term = lam("x", "A", lam("x", "B", DI("x", "B")))
    assert leaf_annotation_mismatch(term) is None
    assert leaf_annotation_mismatch(lam("x", "A", lam("x", "B", DI("x", "A")))) == ("x", "A", "B")


class _Prover:
    declarations = {}
    typecheck_route = "direct"


def test_the_type_check_refuses_a_wrong_annotation_on_every_route():
    for route in ("direct", "replay", "shadow"):
        prover = _Prover()
        prover.typecheck_route = route
        with pytest.raises(TypeCheckFailed, match="annotated B"):
            typecheck(prover, lam("x", "A", DI("x", "B")), "t", "A -> A", False)
