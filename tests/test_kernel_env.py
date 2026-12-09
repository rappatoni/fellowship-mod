"""The kernel's environments through the Python module (SPEC E.4, kernel/PLAN.md M6): an
environment never changes; declarations, denials, checks and theorems; refusals with the code
of SPEC Part D and Fellowship's wording.  Skipped where the module is not built (``make
kernel``).  AI-written (Claude Opus 5.5)."""

import pytest

aida_kernel = pytest.importorskip("aida_kernel")


@pytest.fixture
def env():
    return aida_kernel.Kernel().env("lk", False)


def code_of(excinfo):
    return excinfo.value.args[0]


class TestCommands:
    def test_declarations_in_order_with_their_kinds(self, env):
        e = env.command("declare N : type.").command("declare P : N -> bool.").command("declare A, B : bool.")
        e = e.command("declare ax : (A -> B).").command("deny d : (~B).").command("declare c : N.")
        assert e.declarations() == [
            ("N", "sort", "type"), ("P", "sort", "N->bool"), ("A", "sort", "bool"), ("B", "sort", "bool"),
            ("ax", "prop", "A->B"), ("d", "moxia", "~B"), ("c", "sort", "N")]   # printed as Fellowship (C.3)

    def test_an_environment_never_changes(self, env):
        e1 = env.command("declare A : bool.")
        e2 = e1.command("declare ax : (A).")
        assert env.declarations() == []
        assert [n for n, _, _ in e1.declarations()] == ["A"]
        assert [n for n, _, _ in e2.declarations()] == ["A", "ax"]

    @pytest.mark.parametrize("command", [
        "declare ax : (B).",        # an axiom over an axiom
        "deny ax : (B).",           # a denial over an axiom
        "declare ax : bool.",       # a symbol over an axiom
        "declare A : (B).",         # an axiom over a symbol
        "declare C, C : bool.",     # twice in one declaration
    ])
    def test_a_taken_name_is_refused_not_replaced(self, env, command):
        """D-08, decided by the author 2026-12-09 (kernel/PLAN.md item 37)."""
        e = env.command("declare A, B : bool.").command("declare ax : (A).")
        with pytest.raises(aida_kernel.KernelError) as excinfo:
            e.command(command)
        assert code_of(excinfo) == "Name_clash"
        assert e.declarations()[2:] == [("ax", "prop", "A")]

    @pytest.mark.parametrize("command, code", [
        ("declare _ : bool.", "Affine_declared"),                      # D-06
        ("declare _ : (A).", "Affine_declared"),
        ("deny _ : (A).", "Affine_declared"),
        ("declare z : c.", "Not_a_sort"),                              # D-05
        ("declare g : N -> c.", "Not_a_sort"),
        ("declare ax : (forall x:c, A).", "Not_a_sort"),
        ("declare ax : (forall p:bool, p).", "Predicate_variable"),    # D-20
        ("declare ax : (exists P:N -> bool, A).", "Predicate_variable"),
        ("declare ax : (forall S:type, A).", "Predicate_variable"),
    ])
    def test_decided_refusals_of_the_environment(self, env, command, code):
        """D-05, D-06, D-20 (kernel/PLAN.md item 37): only names of sort type are sorts, _ is
        never declared, no quantifier over propositions, predicates or sorts is written."""
        e = env.command("declare N : type.").command("declare c : N.").command("declare A : bool.")
        with pytest.raises(aida_kernel.KernelError) as excinfo:
            e.command(command)
        assert code_of(excinfo) == code

    @pytest.mark.parametrize("command, code, wording", [
        ("declare f : X -> Y.", "Undefined", "Symbol Y undefined"),
        ("declare a : (A).", "Undefined", "Symbol A undefined"),
        ("declare x : (N).", "Prop_kind", None),
        ("declare A : bool", "Parse_error", None),
    ])
    def test_refusals_with_code_and_wording(self, env, command, code, wording):
        e = env.command("declare N : type.")
        with pytest.raises(aida_kernel.KernelError) as excinfo:
            e.command(command)
        assert code_of(excinfo) == code
        if wording:
            assert excinfo.value.args[1] == wording

    def test_a_taken_sort_name_is_refused(self, env):
        e = env.command("declare A : bool.")
        with pytest.raises(aida_kernel.KernelError) as excinfo:
            e.command("declare A : bool.")
        assert code_of(excinfo) == "Name_clash"

    def test_the_logic(self):
        k = aida_kernel.Kernel()
        assert (k.env().logic, k.env().minimal) == ("lk", False)
        assert (k.env("lj", True).logic, k.env("lj", True).minimal) == ("lj", True)
        with pytest.raises(ValueError):
            k.env("ll", False)


class TestChecksAndTheorems:
    @pytest.fixture
    def doc(self, env):
        return env.command("declare A, B : bool.").command("declare ax : (A -> B).").command("deny d : (B).")

    def test_check_gives_the_verdict_and_the_sites(self, doc):
        assert doc.check("theorem t : (A -> A).", r"\x:A.x") == ("accepted strict", [])
        verdict, sites = doc.check("theorem t : (A -> B).", r"\x:A.?1")
        assert verdict == "accepted" and len(sites) == 1 and "obligation right" in sites[0]
        assert doc.check("theorem t : (A -> B).", r"\x:A.x")[0].startswith("refused Not_trivial")

    def test_a_theorem_and_a_denial_enter_the_environment(self, doc):
        e = doc.add_theorem("theorem t : (A -> A).", r"\x:A.x")
        e = e.add_theorem("antitheorem u : (B).", "d")
        assert e.declarations()[-2:] == [("t", "prop", "A->A"), ("u", "moxia", "B")]
        assert e.check("theorem s : (A -> A).", "t") == ("accepted strict", [])

    def test_a_theorem_with_sites_left_is_refused(self, doc):
        with pytest.raises(aida_kernel.KernelError) as excinfo:
            doc.add_theorem("theorem t : (A -> B).", r"\x:A.?1")
        assert code_of(excinfo) == "Instr_misuse"

    def test_a_wrong_term_is_refused_with_its_code(self, doc):
        with pytest.raises(aida_kernel.KernelError) as excinfo:
            doc.add_theorem("theorem t : (A -> B).", r"\x:A.x")
        assert code_of(excinfo) == "Not_trivial"
        assert "t" not in [n for n, _, _ in doc.declarations()]

    def test_a_statement_with_referents_is_never_entered(self, env):
        e = env.command("declare iota : type.").command("declare P : iota -> bool.")
        with pytest.raises(aida_kernel.KernelError) as excinfo:
            e.add_theorem("theorem t : (P[?x] -> P[?x]).", r"\y:P ?x.y")
        assert code_of(excinfo) == "Referent_qed"
        assert e.check("theorem t : (P[?x] -> P[?x]).", r"\y:P ?x.y")[0] == "accepted"

    def test_a_statement_that_is_not_a_proposition_is_refused(self, doc):
        with pytest.raises(aida_kernel.KernelError) as excinfo:
            doc.check("theorem t : (C -> C).", r"\x:C.x")
        assert code_of(excinfo) == "Undefined"
