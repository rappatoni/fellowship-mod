"""Derived connectives (tasks.org, aida-derived-negation): the wrapper
elaborates ~A to A -> false in everything it sends, so Fellowship never sees
a primitive negation."""

import pytest
from pathlib import Path

from core.ac.derived import elaborate, elaborate_command
from core.ac.prop import Prop
from core.dc.debate_graph import canonical_prop
from wrap.cli import setup_prover
from wrap.prover import ProverError


@pytest.mark.parametrize("text, expected", [
    ("~A", "A -> false"),
    ("~~A", "(A -> false) -> false"),
    ("~A -> B", "(A -> false) -> B"),
    ("A - ~B", "A-B -> false"),          # - binds more loosely than ->
    ("forall x:S, ~P[x]", "forall x:S, P[x] -> false"),
    ("exists x:S, ~(P[x] -> Q[x])", "exists x:S, (P[x] -> Q[x]) -> false"),
    ("A -> B", "A -> B"),
])
def test_elaborate_replaces_negation_by_its_definition(text, expected):
    assert elaborate(Prop.parse(text)).to_command() == expected


@pytest.mark.parametrize("command, expected", [
    # declarations, cuts and theorems: every parenthesised group is a proposition
    ("declare r : (~Q -> P).", "declare r : ((Q -> false) -> P)."),
    ("cut (~A) x.", "cut (A -> false) x."),
    ("theorem t : (~~A).", "theorem t : ((A -> false) -> false)."),
    ("antitheorem t : [?x:S] (~P[?x]).", "antitheorem t : [?x:S] (P[?x] -> false)."),
    ("declare a, b : (~A), (B).", "declare a, b : (A -> false), (B)."),
    # first-order terms sit in brackets and are left alone
    ("elim [f x].", "elim [f x]."),
    # nothing to elaborate: the command is returned unchanged, spacing included
    ("declare r :   (A ->B).", "declare r :   (A ->B)."),
    ("elim.", "elim."),
    # a quoted part is never a proposition
    ('cut (~A) x. "~"', 'cut (A -> false) x. "~"'),
])
def test_elaborate_command_rewrites_only_propositions(command, expected):
    assert elaborate_command(command) == expected


def test_an_unreadable_group_is_left_for_fellowship_to_refuse():
    assert elaborate_command("cut (~A ->) x.") == "cut (~A ->) x."


def test_the_graph_takes_both_spellings_as_one_statement():
    assert canonical_prop("~A") == canonical_prop("A -> false")
    assert canonical_prop("~A -> B") == canonical_prop("(A->false)->B")


@pytest.fixture
def prover():
    prover = setup_prover()
    yield prover
    prover.close()


@pytest.mark.fellowship   # tests Fellowship itself: runs on its backend (tests/conftest.py)
def test_fellowship_receives_the_elaborated_proposition():
    prover = setup_prover()
    prover.send_command("declare A : bool.")
    state = prover.send_command("declare na : (~A).")
    # what Fellowship declared is what it was sent: an arrow into falsum
    reported = {d["name"]: d.get("prop") for d in state["decls"]}
    assert reported["na"].strip('"') == "A->false"
    # and the wrapper keeps the declaration as the user wrote it
    assert str(prover.declarations["na"]) == "~A"
    prover.close()


def test_a_negation_that_cannot_be_elaborated_is_never_sent(prover):
    with pytest.raises(ProverError, match="never sees one"):
        prover.send_command("declare broken : (~A ->).")


# -- written propositions -------------------------------------------------

from core.ac.derived import written_propositions   # noqa: E402


@pytest.mark.parametrize("command, expected", [
    ("declare r : (~Q -> P).", {"r": "~Q -> P"}),
    ("declare a, b : (~A).", {"a": "~A", "b": "~A"}),
    ("theorem t : [?x:S] (~P[?x]).", {"t": "~P[?x]"}),
    ("declare A, B : bool.", {}),
    ("cut (~A) x.", {}),
])
def test_written_propositions(command, expected):
    assert written_propositions(command) == expected


# -- tactic neg, elim refused, the user's spelling ---------------------------

import io                                            # noqa: E402
import warnings                                      # noqa: E402
from contextlib import redirect_stdout               # noqa: E402

from wrap.interpreter import Interpreter             # noqa: E402
from wrap.service import Service                     # noqa: E402
from wrap.syntax import parse_units                  # noqa: E402

HEAD = "declare A, B, C, D : bool.\ndeclare a : (A).\ndeclare na : (~A).\n"


def check(prover, text):
    with warnings.catch_warnings(), redirect_stdout(io.StringIO()):
        warnings.simplefilter("ignore")
        return Service.of(prover).check(text)


def refusals(report):
    return [(e.text, e.message) for e in report.entries if e.status in ("refused", "error", "fatal")]


def term_of(prover, name):
    from pres.gen import pres_str
    return pres_str(prover.get_argument(name).body)


def test_tactic_neg_proves_a_negation_with_the_definitions_rules(prover):
    report = check(prover, "lk.\n" + HEAD + "argument nna : (~~A).\ntactic neg.\ntactic neg.\naxiom a.\ndixi.\n")
    assert refusals(report) == []
    term = term_of(prover, "nna")
    # λ proves ~A and the stack t*_F_ refutes it: no wrapper of the prover's
    assert "λH2:~A.μH3:false.<H2:~A||a:A*_F_>" in term
    assert prover.get_argument("nna").conclusion == "~~A"


def test_tactic_neg_names_the_hypothesis(prover):
    report = check(prover, "lk.\n" + HEAD + "argument n : (~A -> ~A).\nelim h.\ntactic neg k.\n"
                   "cut (~A) w.\naxiom h.\ntactic neg.\naxiom k.\ndixi.\n")
    assert refusals(report) == []
    assert "λk:A." in term_of(prover, "n")


def test_tactic_neg_refutes_a_negation_with_the_falsum_eliminator(prover):
    report = check(prover, "lk.\n" + HEAD + "argument x : (B).\ncut (~A) g.\naxiom na.\ntactic neg.\naxiom a.\ndixi.\n")
    assert refusals(report) == []
    assert "<na:~A||a:A*_F_>" in term_of(prover, "x")


def test_tactic_neg_leaves_the_goals_as_the_negation_rule_did(prover):
    # `tactic neg` is several Fellowship steps, and `next` after it lands
    # where it did after Fellowship's own negation rule
    # (tests/discourse/donkey.fspy's shape).
    report = check(prover, "lk.\n" + HEAD + "argument d : (A - ~B - ~C - ~D).\n"
                   "elim.\ntactic neg.\nnext.\nelim.\ntactic neg.\nnext.\nelim.\ntactic neg.\nnext.\ndixi.\n")
    assert refusals(report) == []


@pytest.mark.parametrize("logic", ["lj", "minimal"])
def test_tactic_neg_in_other_logics(prover, logic):
    if logic == "minimal":
        # no falsum eliminator: the rules of A -> false, as Fellowship's were
        text = ("minimal.\n" + HEAD + "argument n : (~A).\ntactic neg h.\nnext.\ndixi.\n"
                "argument x : (B).\ncut (~A) g.\naxiom na.\ntactic neg.\naxiom a.\nnext.\ndixi.\n")
    else:
        text = ("lj.\n" + HEAD + "argument nna : (~~A).\ntactic neg.\ntactic neg.\naxiom a.\ndixi.\n"
                "argument x : (B).\ncut (~A) g.\naxiom na.\ntactic neg.\naxiom a.\ndixi.\n")
    report = check(prover, text)
    assert refusals(report) == []


def test_elim_on_a_negation_is_refused(prover):
    report = check(prover, "lk.\n" + HEAD + "argument nna : (~~A).\nelim.\ndixi.\n")
    (text, message), = refusals(report)
    assert text == "dixi" and "`tactic neg` proves it" in message
    assert prover.get_argument("nna") is None


def test_elim_on_an_arrow_into_falsum_is_fellowships(prover):
    # written as an arrow, it is decomposed by the arrow's rules
    report = check(prover, "lk.\n" + HEAD + "argument n : ((A -> false) -> false).\nelim h.\n"
                   "cut (A -> false) z.\naxiom h.\nelim.\naxiom a.\nelim.\ndixi.\n")
    assert refusals(report) == []


def test_elim_on_a_negation_is_refused_at_the_prompt(prover):
    interpreter = Interpreter(prover, live=True)
    statuses = []
    with warnings.catch_warnings(), redirect_stdout(io.StringIO()):
        warnings.simplefilter("ignore")
        prover.new_document()
        for item in parse_units("lk.\n" + HEAD + "argument nna : (~~A).\nelim.\ntactic neg.\n"
                                "tactic neg.\naxiom a.\ndixi.\n"):
            statuses.append((item.text, interpreter.execute(item).status))
    assert ("elim", "refused") in statuses
    assert statuses[-1] == ("dixi", "ok")


@pytest.mark.parametrize("step, why", [
    ("tactic neg", "needs a negation at the focused goal"),
    ("tactic pop", "no such tactic"),
])
def test_a_tactic_that_cannot_run_is_refused(prover, step, why):
    report = check(prover, "lk.\n" + HEAD + f"argument b : (B).\n{step}.\ndixi.\n")
    (_text, message), = refusals(report)
    assert why in message


def test_declarations_keep_the_users_spelling(prover):
    check(prover, "lk.\n" + HEAD + "declare r : (~B -> ~C).\n")
    assert str(prover.declarations["r"]) == "~B->~C"


# -- the migration tool ----------------------------------------------------

def test_the_migration_tool_rewrites_elim_on_a_negation(prover, tmp_path):
    import sys
    sys.path.insert(0, str(Path(__file__).parent.parent / "tools"))
    import migrate_negation
    script = tmp_path / "old.fspy"
    script.write_text("lk.\n" + HEAD + "argument nna : (~~A).\nelim.\nelim.\naxiom a.\ndixi.\n"
                      "argument x : (B).\ncut (~A) g.\naxiom na.\nelim.\naxiom a.\ndixi.\n")
    with warnings.catch_warnings(), redirect_stdout(io.StringIO()):
        warnings.simplefilter("ignore")
        text, changes = migrate_negation.migrate(prover, str(script))
    assert [(old, new) for _span, old, new in changes] == [("elim", "tactic neg")] * 3
    migrated = migrate_negation.rewrite(text, changes)
    assert refusals(check(prover, migrated)) == []


# -- co-negation, -A := true - A --------------------------------------------

from core.ac.derived import has_derived              # noqa: E402
from core.ac.prop import PCoNeg                       # noqa: E402
from core.dc.tactics import _goal_list, focused_goal, run_tactic   # noqa: E402


@pytest.mark.parametrize("text, expected", [
    ("-A", "true-A"),
    ("A - -B", "A-(true-B)"),
    ("-A -> B", "(true-A) -> B"),
    ("-~A", "true-A -> false"),           # - binds more loosely than ->
    ("A - B", "A-B"),
])
def test_co_negation_is_elaborated(text, expected):
    assert elaborate(Prop.parse(text)).to_command() == expected


def test_a_minus_without_left_operand_is_co_negation():
    assert isinstance(Prop.parse("-A"), PCoNeg)
    assert canonical_prop("-A") == canonical_prop("true - A")
    for text, derived in (("A - B", False), ("cut (-A) x.", True), ("declare f : N -> N.", False),
                          ("(A - -B)", True), ("P[x]-Q", False), ('"-A"', False)):
        assert has_derived(text) is derived, text
    assert elaborate_command("cut (-A) x.") == "cut (true-A) x."


def test_tactic_coneg_proves_and_refutes_a_co_negation(prover):
    report = check(prover, "lk.\n" + HEAD + "argument ca : (-A).\ntactic coneg.\nby default.\ndixi.\n"
                   "counterargument r : (-A).\ntactic coneg x.\naxiom a.\ndixi.\n")
    assert refusals(report) == []
    assert prover.get_argument("ca").conclusion == "-A"
    assert "*_T_" in term_of(prover, "ca")                     # e*_T_
    assert "λx:A.μ'H1:true.<a:A||x:A>" in term_of(prover, "r")  # λ̄x:A.μ̃z:true.<a||x>


def test_elim_on_a_co_negation_is_refused(prover):
    report = check(prover, "lk.\n" + HEAD + "argument ca : (-A).\nelim.\ndixi.\n")
    (_text, message), = refusals(report)
    assert "`tactic coneg` proves it" in message


def _metas(state):
    return [focused_goal({"goals": [g], "current-goal-index": 1})["meta"] for g in _goal_list(state)]


@pytest.mark.parametrize("tactic, written, elaborated", [
    ("tactic neg", "~A", "A->false"), ("tactic coneg", "-A", "true-A")])
@pytest.mark.parametrize("side", ["rhs", "lhs"])
@pytest.mark.parametrize("cuts", [
    ["cut (B) w.", "next.", "cut (C) v.", "next.", "cut ({p}) x."],
    ["cut ({p}) x.", "next.", "cut (B) w.", "next.", "cut (C) v."],
    ["cut (B) w.", "next.", "cut ({p}) x.", "next.", "cut (C) v."],
    ["cut (B) w.", "cut ({p}) x."],
    ["cut (B) w.", "next.", "cut (C) v.", "cut (D) u.", "cut ({p}) x."],
])
def test_a_wrapper_tactic_leaves_the_goals_as_one_fellowship_tactic(prover, tactic, written,
                                                                   elaborated, side, cuts):
    """A wrapper tactic is several Fellowship steps, and leaves the goals as
    one Fellowship tactic would: its goals in place of the focused one, the
    others where they were.  (Fellowship used to reverse the goals before
    the focused one at every tactic: tactics.ml, split_list.)"""
    prover.send_command("declare A, B, C, D, E : bool.")
    state = prover.send_command("theorem t : (E).")
    for command in cuts:
        state = prover.send_command(command.format(p=written))
    for _ in range(len(_goal_list(state))):
        goal = focused_goal(state)
        if goal["prop"] == elaborated and goal["side"] == side:
            break
        state = prover.send_command("next.")
    else:
        prover.send_command("discard theorem.")
        pytest.skip("no such goal in this shape")
    before = _metas(state)
    k = int(state["current-goal-index"])
    target, goals_before, goals_after = before[k - 1], before[:k - 1], before[k:]
    state = run_tactic(tactic, lambda c: prover.send_command(c), state, minimal=False)
    after = _metas(state)
    new = [m for m in after if m.startswith(target + ".")]
    prover.send_command("discard theorem.")
    assert after == goals_before + new + goals_after
    assert after[int(state["current-goal-index"]) - 1] in new        # focused on what it leaves
