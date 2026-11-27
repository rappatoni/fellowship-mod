"""A generic mover reaches a node at an instance of its conclusion.

An argument about a referent (``gen : M [?e]``, ``face : Correct [?f]``)
concludes a generic statement, while the argument it answers has a node
on an instance (``M e1``, ``Correct f1``).  The move check used to compare
the statements literally and refused ``undermine gen duty``; it now takes
the instances of the mover's statement in the debate's graph
(core/dc/debate.py, ``mover_statements``).
"""

import io
import warnings
from contextlib import redirect_stdout
from pathlib import Path

import pytest

from wrap.cli import execute_script, setup_prover
from wrap.service import ContentRefused, Service

FIXTURE = Path(__file__).parent / "debate_generic_mover.fspy"


@pytest.fixture(scope="module")
def service():
    prover = setup_prover()
    with warnings.catch_warnings(), redirect_stdout(io.StringIO()):
        warnings.simplefilter("ignore")
        execute_script(prover, str(FIXTURE), strict=True, isolate=False,
                       render_files=False, stop_marker=False)
    yield Service.of(prover)
    prover.close()


def test_the_generic_moves_are_taken(service):
    moves = {name: [(m.verb, m.argument, m.target) for m in d.moves]
             for name, d in service.session.debates.items()}
    assert moves["d_gen"] == [(None, "duty", None), ("undermine", "gen", "duty")]
    assert moves["d_face"] == [(None, "no_cor", None), ("rebut", "face", "no_cor")]


@pytest.mark.parametrize("verb, mover, target", [
    ("rebut", "gen", "duty"),        # duty presumes M e1: not an obligation
    ("undermine", "face", "no_cor"), # no_cor owes Correct f1: not a presumption
    ("support", "gen", "duty"),      # gen refutes M ?e; duty has no refutation of an instance
])
def test_a_generic_mover_is_still_checked(service, verb, mover, target):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        service.start_debate(f"d_{verb}_{mover}", "D [e1]", "pro", "closed")
        try:
            service.move("duty")
            if target != "duty":
                service.move(target)
            with pytest.raises(ContentRefused, match=f"{verb}: '{mover}'"):
                service.move(mover, verb, target)
        finally:
            service.close_debate()
