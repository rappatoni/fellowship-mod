"""kernel/tools/trace_to_cert.py: the kernel's certificate from a step trace
(G0 review, amendment 2; kernel/SPEC.org, Part E.1).  The explicit term is
Fellowship's final term with each command's formula written in, <t:P:e>;
the formulas come from the statement and from the goals a cut made."""
import sys
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "kernel" / "tools"))
import trace_to_cert  # noqa: E402


def goal(meta, side, prop, kind="goal", ccls=()):
    return ["goal", ["meta", meta], ["kind", kind], ["side", side], ["active-prop", prop], ["hyps"],
            ["ccls", *[[["name", n], ["prop", p], ["visible", "t"]] for n, p in ccls]], ["env"]]


def state(term, goals, index=1, errors=()):
    return {"mode": "subgoals", "current-goal-index": str(index), "goals": goals, "proof-term": term,
            "errors": list(errors), "warnings": [], "notes": []}


HEADER = {"id": "x", "logic": {"lj": False, "minimal": False}, "env": ["declare A, B : bool."],
          "statement": "theorem t : (A).", "side": "proof", "end": "discard", "sent": None,
          "opened": state(";:thesis:A.<?1||thesis>", [goal("1", "rhs", "A")])}

CUT = state(";:thesis:A.<;:th:A.<?1.1||1.2?>||thesis>",
            [goal("1.1", "rhs", "B->A", ccls=[("th", "A")]), goal("1.2", "lhs", "B->A", ccls=[("th", "A")])])
DELEGATED = state(";:thesis:A.<;:th:A.<!1.1||1.2?>||thesis>",
                  [goal("1.1", "rhs", "B->A", "delegation", [("th", "A")]),
                   goal("1.2", "lhs", "B->A", ccls=[("th", "A")])])
NEXT = dict(DELEGATED, **{"current-goal-index": "2"})
REFUSED = dict(NEXT, errors=["y is neither in your hypothesis nor in your conclusion."])
ELIM = state(";:thesis:A.<;:th:A.<!1.1||?1.2.1*1.2.2?>||thesis>",
             [goal("1.1", "rhs", "B->A", "delegation", [("th", "A")]), goal("1.2.1", "rhs", "B"),
              goal("1.2.2", "lhs", "A", ccls=[("th", "A")])], index=2)
STEPS = [{"command": "cut (B -> A) th.", "state": CUT}, {"command": "by default.", "state": DELEGATED},
         {"command": "next.", "state": NEXT}, {"command": "axiom y.", "state": REFUSED},
         {"command": "elim.", "state": ELIM}]


def test_the_formulas_of_the_statement_and_of_a_cut_are_written_in():
    term, fellowship, unknown = trace_to_cert.explicit_term(HEADER, STEPS, ELIM)
    assert term == ";:thesis:A.<;:th:A.<!1.1:B->A:?1.2.1*1.2.2?>:A:thesis>"
    assert fellowship == ELIM["proof-term"] and unknown == 0


def test_the_certificate_lists_sites_and_refused_steps():
    text = trace_to_cert.certificate(HEADER, STEPS, ELIM)
    assert "term-origin fellowship\n" in text
    assert "verdict accepted\n" in text
    assert "site 1.1 delegation right : hyps  ; ccls th:A ; vars  ; B->A" in text
    assert "refused-step 4 Hyp_ccl_match `axiom y.`" in text


def test_a_command_of_no_aida_step_has_no_formula():
    pair = state(";:thesis:A.<;:th:A.<?1.1||1.2?>||thesis>", [goal("1.1", "rhs", "B")])
    header = dict(HEADER, opened=state(";:thesis:A.<?1||thesis>", [goal("1", "rhs", "A")]))
    term, _, unknown = trace_to_cert.explicit_term(header, [{"command": "elim h.", "state": pair}], pair)
    assert term == ";:thesis:A.<;:th:A.<?1.1::1.2?>:A:thesis>" and unknown == 1


@pytest.mark.parametrize(("prop", "kind"), [
    (r"A/\B", "conjunction"), (r"A\/B/\C", "disjunction"),
    (r"A->B/\C", None), (r"A/\B-C", None), (r"forall x:N,A/\B", None),
])
def test_fragment_uses_the_connective_of_the_eliminated_goal(prop, kind):
    opened = state("", [goal("1", "rhs", prop)])
    header = dict(HEADER, opened=opened)
    steps = [{"command": "elim.", "state": dict(opened, errors=["refused"])},
             {"command": "elim.", "state": dict(opened, mode="success")}]
    assert trace_to_cert.outside_elimination(header, steps) == (
        f"fragment outside {kind} at step 2" if kind else None)
    assert trace_to_cert.outside_elimination(header, [{"command": "axiom ax.", "state": opened}]) is None


def test_term_expectations_belong_to_their_divergent_statement(tmp_path):
    script = tmp_path / "marked.fsp"
    script.write_text("(* divergence D-16: kernel refuses at step 6 with Not_trivial *)\n"
                      "(* term-verdict refused AnnotationMismatch at 1.1.1 *)\n"
                      "theorem bad : (A).\n"
                      "(* divergence D-18: kernel goals differ from step 1 *)\n"
                      "antitheorem next : (B).\n")
    assert trace_to_cert.divergences(script) == {
        "bad": ("D-16", 6, "Not_trivial", ("term-verdict refused AnnotationMismatch at 1.1.1",)),
        "next": ("D-18", 1, None, ()),
    }


def test_a_change_outside_the_focused_site_is_refused():
    wrong = dict(CUT, **{"proof-term": ";:thesis:B.<;:th:A.<?1.1||1.2?>||thesis>"})
    with pytest.raises(trace_to_cert.NotBuilt, match="outside the focused site"):
        trace_to_cert.explicit_term(HEADER, [{"command": "cut (B -> A) th.", "state": wrong}], wrong)


def test_a_listed_divergence_carries_the_kernels_verdict_and_fellowships():
    header = dict(HEADER, statement="theorem bad : (forall x:N, forall y:N, R [x] [y]).", end="qed")
    done = state(";:thesis:A.<?1||thesis>", [goal("1", "rhs", "A")])
    text = trace_to_cert.certificate(dict(header, opened=done), [], dict(done, goals=[]),
                                     ["kernel/corpus-src/divergences/01-underscore-forall-twice.fsp"])
    assert "verdict refused Affine_first_order_binder at step 1\ndivergence D-15 fellowship accepted strict" in text
