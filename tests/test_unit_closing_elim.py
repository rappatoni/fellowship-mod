"""Discharging the unit that closes an application chain.

Eliminating an arrow into ``false`` leaves the falsum as an open goal, so
it needs a closing ``elim``.  A negation is no exception: Fellowship sees
``~A`` as ``A -> false`` (tasks.org, aida-derived-negation), so its falsum
gets the closing ``elim`` too, and so does every ⊤.  Every sequence below
was replayed against the prover when this test was written.
"""
from core.ac.grammar import Grammar, ProofTermTransformer
from core.ac.instructions import InstructionsGenerationVisitor
from core.comp.enrich import PropEnrichmentVisitor


DECLARATIONS = {
    "A": "bool", "B": "bool", "C": "bool",
    "rule4": "A->C->false", "neg": "~C",
    "n": "~A", "a": "A", "elur1": "(true-A)-B",
    "P": "bool", "Q": "bool", "R": "bool", "qRule": "(R->false)->Q",
}


def _instructions(term, assumptions=None):
    body = ProofTermTransformer().transform(Grammar().parser.parse(term))
    body = PropEnrichmentVisitor(assumptions=assumptions or {},
                                 axiom_props=DECLARATIONS).visit(body)
    return list(InstructionsGenerationVisitor().return_instructions(body))


def test_arrow_into_falsum_gets_a_closing_elim():
    instructions = _instructions("μ'rule:C.<rule4:A->C->false||!1.2.1:A*rule:C*_F_>")

    assert instructions == [
        "cut (A -> C -> false) rule",
        "axiom rule4",
        "elim",
        "by default",
        "next",
        "elim",
        "axiom rule",
        "elim",
    ]


def test_a_negation_falsum_gets_its_closing_elim_too():
    instructions = _instructions("μ'rule:C.<neg:~C||rule:C*_F_>")

    assert instructions == ["cut (~C) rule", "axiom neg", "elim", "axiom rule", "elim"]


def test_truth_closing_a_chain_always_gets_an_elim():
    # Dual of the falsum case: ⊤ is never consumed by the elimination that
    # produced it.
    instructions = _instructions(
        "μtester:A.<μelur:A.<1.1.1:B!*elur:A*_T_||elur1:(true-A)-B>||tester:A>"
    )

    assert instructions == [
        # `-` is left associative for the command parser, so the redundant
        # parentheses are no longer emitted; the prover reads `true-A-B` and
        # `(true-A)-B` as the same proposition.
        "cut (true-A-B) elur",
        "elim",
        "by default",
        "next",
        "elim",
        "moxia elur",
        "elim",
        "moxia elur1",
    ]


def test_a_cut_on_a_negation_is_a_cut():
    # μ'H2:~A.<H2||chain*_F_> is the shape Fellowship's own negation rule used
    # to build, a wrapper the generator skipped.  Fellowship never sees a
    # negation now, so a term of that shape is an ordinary cut on ~A, and it
    # replays as one.
    instructions = _instructions(
        "μthesis:B.<μH1:B.<n||μ'H2:¬A.<H2||a*_F_>>||thesis>"
    )

    assert instructions == ["cut (~A) H1", "axiom n", "cut (~A) H2", "axiom H2", "elim",
                            "axiom a", "elim"]


def test_free_standing_negation_proof_keeps_its_own_commands():
    # A proof of R->false built from a context-side default for R: the shape
    # `tactic neg` builds, λh:R.μ_:⊥.<h||X>, generates its introduction, cut
    # and axiom.
    instructions = _instructions(
        "μ'rule:Q.<qRule:(R->false)->Q||λh:R.μalpha:⊥.<h:R||1.2.1.1.2:R!>*rule:Q>",
        assumptions={},
    )

    assert instructions == [
        "cut ((R -> false) -> Q) rule",
        "axiom qRule",
        "elim",
        "elim h",
        "cut (R) alpha",
        "axiom h",
        "by default",
        "next",
        "moxia rule",
    ]
