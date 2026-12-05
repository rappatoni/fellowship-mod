"""Eta-reduction and shape comparison refuse first-order terms.

They are Milestone B: their first-order rules are not settled.  Until then
they must fail loudly rather than fall through silently.

(The legacy reducer, grafting and structural matching that used to be
guarded here were removed with the legacy term-level commands, tasks.org
aida-retire-deprecated-term-commands.)
"""

import warnings

import pytest

from core.ac.alt_structure import _same_tree
from core.ac.ast import FirstOrderNotSupported, first_order_node
from core.ac.resolve import resolve
from core.ac.signature import Declaration
from core.ac.syntax import parse_proof_term
from core.comp.reduce import EtaReducer


DECLS = {
    "N": Declaration("type", "sort"),
    "O": Declaration("N", "sort"),
    "P": Declaration("N->bool", "sort"),
}


def first_order(text="μt:P O.<a||O*t>"):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        return resolve(parse_proof_term(text), DECLS)


def propositional(text="μt:A.<a||b*t>"):
    return parse_proof_term(text)


# ---------------------------------------------------------------------------
#  Detection
# ---------------------------------------------------------------------------


def test_a_propositional_term_has_no_first_order_node():
    assert first_order_node(propositional()) is None


def test_a_first_order_node_is_found_however_deep():
    assert first_order_node(first_order()) is not None


def test_the_error_names_the_operation_and_the_construct():
    with pytest.raises(FirstOrderNotSupported) as failure:
        EtaReducer().reduce(first_order())
    assert "Eta reduction" in str(failure.value)
    assert "ConsFO" in str(failure.value)


# ---------------------------------------------------------------------------
#  Each deferred operation refuses
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    "operation",
    [
        pytest.param(lambda t: EtaReducer().reduce(t), id="eta_reduction"),
        pytest.param(lambda t: _same_tree(t.context, t.context), id="shape_comparison"),
    ],
)
def test_deferred_operations_refuse_first_order_terms(operation):
    with pytest.raises(FirstOrderNotSupported):
        operation(first_order())


# ---------------------------------------------------------------------------
#  Propositional work is untouched
# ---------------------------------------------------------------------------


def test_eta_reduction_still_accepts_a_propositional_term():
    assert EtaReducer().reduce(propositional()) is not None
