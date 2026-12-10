"""The comparison of Fellowship's state and the kernel's (wrap/backends/compare.py) on the
divergences the author decided on 2026-12-09 (kernel/PLAN.md item 37, kernel/DIVERGENCES.org).
AI-written (Claude Opus 5.5)."""
import hashlib

from wrap.backends.compare import classify, compare, registered, unmerged


def goal(prop, side="rhs", hyps=(), meta="1"):
    hyp_node = ["hyps"] + [[["name", n], ["prop", p], ["visible", "t"]] for n, p in hyps]
    return ["goal", ["meta", meta], ["kind", "goal"], ["side", side], ["active-prop", prop],
            hyp_node, ["ccls"], ["env"]]


def state(goals=None, errors=(), warnings=(), term=";:thesis:A.<?1||thesis>"):
    return {"mode": "subgoals" if goals else "idle", "current-goal-index": "1" if goals else "0",
            "goals": goals or [], "errors": list(errors), "warnings": list(warnings), "notes": [],
            "proof-term": term, "proof-term-hash": hashlib.md5(term.encode()).hexdigest()}


def test_identical_states_are_the_same():
    s = state([goal("A")])
    assert classify("idtac.", s, s) == ("same", [])


def test_the_kernels_name_warning_is_not_a_difference():
    """D-04, D-17: kept, with a warning only the kernel gives."""
    fs = state([goal("A")])
    warning = "The hypothesis ax takes the name of the theorem ax, and hides it from axiom ax."
    ks = state([goal("A")], warnings=[warning])
    assert classify("cut (A) ax.", fs, ks)[0] == "same"
    other = state([goal("A")], warnings=["Something else."])
    assert classify("cut (A) ax.", fs, other)[0] == "differ"


def test_goals_compare_up_to_bound_names_and_merged_quantifiers():
    """D-01 and D-02: the kernel's goal may print forall x,y:N where Fellowship prints the nested
    quantifiers, and a renamed binder may have another name."""
    fs = state([goal("forall x:N,forall y:N,R x y")])
    ks = state([goal("forall a,b:N,R a b")])
    assert not [d for d in compare(fs, ks) if d[0] == "goals"]
    swapped = state([goal("forall a,b:N,R b a")])
    assert [d for d in compare(fs, swapped) if d[0] == "goals"]


def test_a_term_printed_merged_has_fellowships_hash_when_written_nested():
    """D-02: the hash of the kernel's term in Fellowship's nested spelling is checked exactly."""
    nested = ";:thesis:forall x:N,forall y:N,R x y.<?1||thesis>"
    merged = ";:thesis:forall x,y:N,R x y.<?1||thesis>"
    assert unmerged(merged) == nested
    fs, ks = state(term=nested), state(term=merged)
    assert not [d for d in compare(fs, ks) if d[0] == "proof-term-hash"]
    wrong = state(term=";:thesis:forall x,y:N,R y x.<?1||thesis>")
    assert [d for d in compare(fs, wrong) if d[0] == "proof-term-hash"]


def test_unmerged_keeps_arrow_sorts_and_other_text():
    assert unmerged("exists f,g:N->N,P (f c)") == "exists f:N->N,exists g:N->N,P (f c)"
    assert unmerged("forall x:N,P x") == "forall x:N,P x"
    assert unmerged("x_forall a,b:N,P") == "x_forall a,b:N,P"


def test_axiom_at_a_refutation_goal_is_d11():
    fs = state([])
    ks = state([goal("A", side="lhs")],
               errors=["axiom closes a proof goal, and this is a refutation goal: use moxia."])
    assert classify("axiom x.", fs, ks)[0] == "D-11"


def test_a_taken_name_at_qed_is_d08():
    ks = state(errors=["A symbol named t is already defined. Be more imaginative !"])
    assert classify("qed.", state(), ks)[0] == "D-08"


def goal_with(prop, side, ccls=(), hyps=()):
    g = goal(prop, side=side, hyps=hyps)
    g[6] = ["ccls"] + [[["name", n], ["prop", p], ["visible", "t"]] for n, p in ccls]
    return g


NOT_TRIVIAL = ["This is not trivial. Work some more."]


def test_closing_up_to_bound_names_is_d01():
    """P37 condition 3: predicted from what the step names, by the wrapper's canonical form."""
    before = state([goal_with("exists z:iota,smiles z", "lhs", ccls=[("alt2", "exists y:iota,smiles y")])])
    fs = state([goal("exists z:iota,smiles z", side="lhs")], errors=NOT_TRIVIAL)
    assert classify("moxia alt2.", fs, state(), before=before)[0] == "D-01"
    assert classify("moxia.", fs, state(), before=before)[0] == "D-01"


def test_a_wrong_closing_is_not_d01():
    """The wrong step engine of G5 (a named step closes whatever the name states) differs."""
    before = state([goal_with("exists z:iota,smiles z", "lhs", ccls=[("alt2", "exists y:iota,frowns y")])])
    fs = state([goal("exists z:iota,smiles z", side="lhs")], errors=NOT_TRIVIAL)
    assert classify("moxia alt2.", fs, state(), before=before)[0] == "differ"


def test_closing_with_a_registered_theorem_up_to_bound_names_is_d01():
    before = state([goal("forall y:N,P y")])
    fs = state([goal("forall y:N,P y")], errors=NOT_TRIVIAL)
    known = {"ax": ("theorem", "forall x:N, P[x]"), "bad": ("theorem", "forall x:N, Q[x]")}
    assert classify("axiom ax.", fs, state(), before=before, known=known)[0] == "D-01"
    assert classify("axiom bad.", fs, state(), before=before, known=known)[0] == "differ"


def test_registered_follows_the_commands_fellowship_accepts():
    known, pending = {}, None
    for command in ["declare ax : (forall x:N, P[x]).", "theorem t : (A -> A).", "qed.", "deny d : (B)."]:
        pending = registered(command, state(), known, pending)
    assert known == {"ax": ("theorem", "forall x:N, P[x]"), "t": ("theorem", "A -> A"), "d": ("denial", "B")}


def test_elim_without_a_name_on_several_names_is_d02():
    before = state([goal("forall x,y:N,R x y")])
    fs = state([goal("R x y", meta="1.1")])
    ks = state([goal("forall y:N,R x y", meta="1.1")])
    assert classify("elim.", fs, ks, before=before)[0] == "D-02"
    wrong = state([goal("forall y:N,R y x", meta="1.1")])
    assert classify("elim.", fs, wrong, before=before)[0] == "differ"


def test_elim_on_a_repeated_name_is_d02():
    before = state([goal("exists x,x:N,P x", side="lhs")])
    fs = state([goal("exists x,x:N,P x", side="lhs")], errors=["Symbols named x,x are already defined. Be more imaginative !"])
    fs["mode"] = "exception"
    ks = state([goal("exists x:N,P x", side="lhs", meta="1.1")])
    assert classify("elim.", fs, ks, before=before)[0] == "D-02"
