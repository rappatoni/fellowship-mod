"""Commands on an argument while a debate is recorded answer in the
debate's context (tasks.org, aida-debate-context-commands): its debate
is built from the debate's scope and ordered by its moves, not from the
document.  And an argument whose name is also a keyword (`attacker`,
`sub`, `attack` ...) can be moved by name."""

import warnings

import pytest

from pres.gen import pres_str
from wrap.cli import setup_prover
from wrap.interpreter import Interpreter
from wrap.service import NotFound, Refused, Service

# `tset` refutes B - B with a default that the debate fills with its own
# hypothesis, so it is strict (the identity); `attacked` argues for B - B,
# owing a refutation of B and presuming B.
DOCUMENT = """declare B:bool.
counterargument tset : B-B.
elim x.
by default.
dixi.
argument attacked : B - B.
elim.
next.
by default.
dixi.
counterargument attacker : B.
by default.
dixi.
"""


@pytest.fixture
def session():
    prover = setup_prover()
    interpreter = Interpreter(prover)
    run(interpreter, DOCUMENT)
    yield prover, interpreter, Service.of(prover)
    prover.close()


def run(interpreter, text):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        outcomes = list(interpreter.run(text))
    failed = [(o.text, o.message) for o in outcomes if o.status not in ("ok", "comment", "cli")]
    assert not failed, failed
    return outcomes


def test_a_closed_debate_answers_for_its_arguments(session):
    prover, interpreter, service = session
    assert service.evaluate("attacked").nf_class == "exception"        # the document hears tset
    run(interpreter, "debate pro closed d : B-B.\nattacked.\n")
    inside = service.evaluate("attacked")
    assert (inside.nf_class, inside.context) == ("open", "d")          # d does not hear tset
    assert service.evaluate("d").nf_class == "open"
    run(interpreter, "cedat tempus.\n")
    after = service.evaluate("attacked")
    assert (after.nf_class, after.context) == ("exception", None)


def test_the_opening_argument_in_context_is_the_debate(session):
    prover, interpreter, service = session
    run(interpreter, "debate pro closed d : B-B.\nattacked.\nattacker.\n")
    mine = service.term("attacked", "unfolded").term
    assert pres_str(mine) == pres_str(prover.debate_term(prover.debates["d"]))


def test_an_argument_outside_a_closed_scope_is_refused(session):
    _prover, interpreter, service = session
    run(interpreter, "debate pro closed d : B-B.\nattacked.\n")
    for ask in (lambda: service.evaluate("tset"), lambda: service.graph("tset"),
                lambda: service.term("tset", "unfolded")):
        with pytest.raises(Refused, match="not in the scope of debate 'd'"):
            ask()
    # the argument's own terms are not a debate's
    assert service.term("tset", "registered").term is not None


def test_an_open_debate_hears_the_document_in_its_order(session):
    _prover, interpreter, service = session
    run(interpreter, "debate pro open o : B-B.\nattacked.\n")
    inside = service.evaluate("tset")
    assert inside.context == "o"
    assert service.evaluate("attacked").nf_class == "exception"        # o hears tset


def test_the_graph_is_the_scopes(session):
    _prover, interpreter, service = session
    run(interpreter, "debate pro closed d : B-B.\nattacked.\n")
    result = service.graph("attacked")
    assert result.debate is not None and result.debate.name == "d"
    assert {e.name for e in result.graph.edges} == {"attacked"}        # no tset, no tset*


def test_an_evaluation_in_context_is_cached_with_the_debate(session):
    _prover, interpreter, service = session
    service.evaluate("attacked")                                       # the document's
    run(interpreter, "debate pro closed d : B-B.\nattacked.\n")
    with pytest.raises(NotFound, match="in debate 'd'"):
        service.term("attacked", "evaluated")
    service.evaluate("attacked")
    assert pres_str(service.term("attacked", "evaluated").term).startswith("?OUT")
    run(interpreter, "attacker.\n")                                    # the debate changed
    with pytest.raises(NotFound, match="in debate 'd'"):
        service.term("attacked", "evaluated")
    run(interpreter, "cedat tempus.\n")
    assert "λ" in pres_str(service.term("attacked", "evaluated").term)  # the document's


def test_the_shared_form_is_refused_in_context(session):
    _prover, interpreter, service = session
    run(interpreter, "debate pro closed d : B-B.\nattacked.\n")
    with pytest.raises(Refused, match="in debate 'd'"):
        service.share("attacked")


@pytest.mark.parametrize("name", ["attacker", "sub", "attack"])
def test_an_argument_named_like_a_keyword_can_be_moved(name):
    prover = setup_prover()
    try:
        interpreter = Interpreter(prover)
        run(interpreter, DOCUMENT.replace("counterargument attacker", f"counterargument {name}"))
        run(interpreter, f"debate pro closed d : B-B.\nattacked.\n{name}.\nundermine {name} attacked.\n")
        assert [m.argument for m in prover.debates["d"].moves] == ["attacked", name, name]
    finally:
        prover.close()


def test_a_keyword_line_outside_a_debate_is_still_the_keyword(session):
    _prover, interpreter, _service = session
    outcomes = list(interpreter.run("attacker.\n"))
    assert outcomes[0].kind == "projection"
