"""Adequacy (debate-graph-spec.org, T3; tasks.org,
aida-judge-by-what-it-stands-for, aida-adequacy-checks): the witness
labelling sigma and the evaluated debate term agree.

Checked for every argument and statement of the fixtures, skeptically and
under every accepting preferred witness:

- IN => value: if sigma labels the issue IN, the evaluated term is a
  value.  Since 2026-10-16 sigma judges every expression by what it
  stands for in the term, so a site is instantiated only by a founded
  derivation; a statement IN without one (an unfounded loop accepted
  credulously) stays an indeterminate, which the discharge names IN -
  still a value.
- value => IN, the converse.
- bare root: if the issue is IN and the normal form is its root site
  alone, the issue is presumed.  A presumption is its own reason; any
  other IN rests on a derivation, and a term that dropped it disagrees
  with the graph about why the issue holds.
- unlabelled site: every site of the unfolded term has a label
  (skeptically; which statements sigma labels does not depend on the
  witness).  A site without one counts as UNDEC when a scaffold is
  decided, so a disagreement about the debate's shape changes verdicts
  without a refusal.
- refused: the evaluations the service refuses are listed and compared
  with the known ones; a debate in lj is refused by design and not
  listed.

An issue is addressed by its key in the document graph, so statements with
referents, which the `issue` syntax cannot write, are checked too.  A
witness obligation ("a witness for ?x of A") is not a proposition and is
left out.

Each known violation names its cause; the mechanisms A-F are those of the
graph/term correspondence under aida-referents-review-findings (tasks.org,
2026-11-19)."""

import glob
import warnings
from collections import Counter
from functools import lru_cache
from pathlib import Path

import pytest

from conftest import DEFAULT_SCRIPTS
from core.ac.ast import ID, DI, Goal, Laog, Deleg, Geled, Mu, Mutilde, ProofTerm
from core.comp.labelled import statement_of
from core.dc.unfold import argument_edge
from wrap.cli import setup_prover
from wrap.service import LabellerMissing, LogicRefused, Service, Target

TESTS = Path(__file__).parent
FIXTURES = sorted({str(TESTS / s) for s in DEFAULT_SCRIPTS}
                  | set(glob.glob(str(TESTS / "minicourse" / "*.fspy")))
                  | set(glob.glob(str(TESTS / "demo" / "*.fspy")))
                  | set(glob.glob(str(TESTS / "exposure" / "*.fspy")))
                  | set(glob.glob(str(TESTS / "first_order" / "*.fspy")))
                  | set(glob.glob(str(TESTS / "discourse" / "*.fspy")))
                  | {str(TESTS / "entrypoints.fspy"), str(TESTS / "circular_supporter.fspy"),
                     str(TESTS / "rationality" / "self_attack_lk.fspy"),
                     str(TESTS / "rationality" / "even_loop_lk.fspy")})

CHECKS = ("IN => value", "value => IN", "bare root", "unlabelled site", "refused")
SITES = (Goal, Laog, Deleg, Geled)
#: core/dc/debate_graph.py, ``witness_key``
WITNESS = "a witness for "
BOTH = ("skeptical", "witness 1")
DRINKER_B = "issue :forall z:Pub,(Dr z->false)->(exists x:Pub,Dr x->(forall y:Pub,Dr y))"
DRINKER = "exists x:Pub,Dr x->(forall y:Pub,Dr y)"
PEIRCE = "forall z:Pub,((Dr z->false)->Dr z)->Dr z"

KNOWN = {check: set() for check in CHECKS}

# -- IN => value ------------------------------------------------------------

#: tests/test1.fspy is an inconsistent document - two strict derivations of
#: EfficientMetro and ~EfficientMetro - and a strict argument facing a
#: strict refutation is the uncatchable exception, whatever the labels say
#: (tasks.org, aida-strict-layer, aida-uncatchable-exception-terminology).
#: Present before 2026-10-16 as well.
KNOWN["IN => value"] |= {("test1.fspy", text, where)
                         for text in ("arg1", "issue :UseMetro", "issue :EfficientMetro",
                                      "issue EfficientMetro:")
                         for where in BOTH}
#: b proves its statement by ex falso under lambda-bound hypotheses, which
#: classify_nf takes for an uncatchable clash (tasks.org,
#: aida-exfalso-under-lambda-exception): tests/first_order/hypothesis_horn.fspy
#: and the drinker's b (tests/discourse).
KNOWN["IN => value"] |= {(fixture, text, where)
                         for fixture in ("hypothesis_horn.fspy", "drinker_closed.fspy",
                                         "drinker_referent.fspy")
                         for text in ("b", DRINKER_B)
                         for where in BOTH}
#: Mechanism B: a pair directly under a lambda has no proposition, so no
#: witness obligation and no witness scaffold; mechanism C: the strict
#: phase does not see an unanswered ? choice (the fixtures' comments).
KNOWN["IN => value"] |= {(fixture, text, where)
                         for fixture, texts in (
                             ("pair_under_binder.fspy",
                              ("r", "issue :forall x:iota,exists y:iota,rich y")),
                             ("strict_owed_choice.fspy", ("w", "issue :exists x:iota,Q x")))
                         for text in texts
                         for where in BOTH}
#: Mechanism G: a statement about an open ? choice put as the issue.  The
#: graph labels it without owing the individual (IN where presumed or
#: supported); the term leaves the choice uncaught, which classify_nf
#: reads as open.  Same family as B and C: the owed individual is not one
#: site that graph and term both read.
KNOWN["IN => value"] |= {(fixture, text, where)
                         for fixture, texts in (
                             ("anaphora.fspy", ("issue :[?c:iota] ⊢ whistles ?c",)),
                             ("anaphora_silent.fspy", ("issue :[?c:iota] ⊢ whistles ?c",)),
                             ("anaphora_two.fspy", (
                                 "issue :[?c:iota, ?d:iota] ⊢ bites ?c ?d"
                                 " = A(A(S:bites,t:w#he_bites_him:?c),t:w#he_bites_him:?d)",
                                 "issue :[?c:iota, ?d:iota] ⊢ bites ?c ?d"
                                 " = A(A(S:bites,t:w#he_bites_it:?c),t:w#he_bites_it:?d)",
                                 "issue [?c:iota, ?d:iota] ⊢ ~bites ?c ?d:")),
                             ("counter_instance.fspy", ("issue :[?c:iota] ⊢ P ?c",)),
                             ("donkey.fspy", ("issue :[?u:iota] ⊢ farmer ?u",
                                              "issue :[?v:iota] ⊢ donkey ?v",
                                              "issue [?v:iota] ⊢ ~donkey ?v:",
                                              "issue [?u:iota, ?v:iota] ⊢ bite ?u ?v:")),
                             ("self_biting.fspy", ("issue :[?c:iota, ?d:iota] ⊢ bites ?c ?d",)),
                             ("self_biting_argued.fspy",
                              ("issue :[?c:iota, ?d:iota] ⊢ bites ?c ?d",)),
                             ("sort_node.fspy", ("issue :[?x:iota] ⊢ farmer ?x",)))
                         for text in texts
                         for where in BOTH}

# -- value => IN --------------------------------------------------------------

#: Mechanism F: the strict-edge collector (core/dc/strict.py) refuses a*
#: because a's term still holds b's ex falso under lambda, which its normal
#: form no longer does; with that check off, both are IN.
KNOWN["value => IN"] |= {("drinker_referent.fspy", text, "skeptical")
                         for text in ("a", f"issue :{DRINKER}")}
#: Mechanism H: require_witnesses owes "a witness for ?y" for a ? parameter,
#: or a binder variable sharing its node, in the issue's context, so the
#: graph labels the statement OUT; the term proves it strictly.  Goes with
#: decision 1 of aida-referents-param-sigils.
KNOWN["value => IN"] |= {(fixture, text, "skeptical")
                         for fixture, text in (
                             ("drinker_referent.fspy", f"issue :[y?:Pub] ⊢ {DRINKER}"),
                             ("drinker_referent.fspy", f"issue :[y?:Pub] ⊢ {PEIRCE}"),
                             ("peirce_fo_lemma.fspy", "issue :[?x:Pub] ⊢ forall z:Pub,Dr z->Dr z"))}

# -- bare root ----------------------------------------------------------------

#: Mechanism A: a scion placed without a substitution under the rootstock's
#: binder has its sites keyed in the rootstock's context, which the label
#: lookup does not weaken; the scion is dropped and the root alone stays.
KNOWN["bare root"] |= {(fixture, text, where)
                       for fixture, texts, wheres in (
                           ("peirce_fo_closed.fspy", ("a", f"issue :{PEIRCE}"), BOTH),
                           ("scion_under_binder.fspy", ("r", "issue :forall x:iota,A"), BOTH),
                           ("weakening.fspy", ("a", "issue :forall y:Pub,Use"), ("witness 1",)))
                       for text in texts
                       for where in wheres}
#: Mechanism G (above): the supporter of bite ?u ?v: rests on the owed
#: individuals, so the term drops it while the graph labels the root IN.
KNOWN["bare root"] |= {("donkey.fspy", "issue [?u:iota, ?v:iota] ⊢ bite ?u ?v:", where)
                       for where in BOTH}
#: By design: an unfounded loop accepted credulously keeps no derivation;
#: its root site is named IN (tests/test_unfold_exposure.py,
#: test_an_unfounded_loop_is_the_bare_delegation and the lesson 8a test
#: after it).  lesson15_capture is the even loop with P argued twice.
KNOWN["bare root"] |= {(fixture, text, where)
                       for fixture, texts, where in (
                           ("site_obligation.fspy",
                            ("argP", "argP2", "argQ", "issue :P", "issue :Q"), "witness 1"),
                           ("lesson8a_cycle.fspy",
                            ("pro", "back", "issue :A", "issue :B"), "witness 1"),
                           ("lesson15_capture.fspy", ("p1", "p2", "issue :P"), "witness 2"))
                       for text in texts}

# -- unlabelled site ----------------------------------------------------------

#: Mechanism A: every site without a label has one under a weaker context.
KNOWN["unlabelled site"] |= {(fixture, text, "skeptical")
                             for fixture, texts in (
                                 ("drinker_closed.fspy", (f"issue :[y?:Pub] ⊢ {DRINKER}",
                                                          f"issue [y?:Pub] ⊢ {DRINKER}:")),
                                 ("drinker_referent.fspy", (f"issue :[y?:Pub] ⊢ {DRINKER}",
                                                            f"issue [y?:Pub] ⊢ {DRINKER}:")),
                                 ("drinker_split.fspy", (f"issue :[y?:Pub] ⊢ {DRINKER}",
                                                         f"issue [y?:Pub] ⊢ {DRINKER}:")),
                                 ("hypothesis_horn.fspy", (f"issue :[y?:Pub] ⊢ {DRINKER}",
                                                           f"issue [y?:Pub] ⊢ {DRINKER}:")),
                                 ("peirce_fo_closed.fspy",
                                  ("a", f"issue :{PEIRCE}", "issue :[z?:Pub] ⊢ forall x:Pub,Dr x->false")),
                                 ("scion_under_binder.fspy",
                                  ("r", "issue :forall x:iota,A", "issue :[x?:iota] ⊢ A")),
                                 ("weakening.fspy", ("a", "issue :forall y:Pub,Use",
                                                     "issue :[y?:Pub] ⊢ Eff", "issue [y?:Pub] ⊢ Eff:")),
                                 ("witness_import.fspy",
                                  ("a", "issue :forall y:Pub,Q y->(exists x:Pub,Q x)",
                                   "issue :[y?:Pub] ⊢ exists x:Pub,Q x")),
                                 ("witness_two.fspy",
                                  ("a", "issue :forall z:Pub,forall y:Pub,Q z->Q y->(exists x:Pub,Q x)",
                                   "issue :[z?:Pub, y?:Pub] ⊢ exists x:Pub,Q x")))
                             for text in texts}

# -- refused ------------------------------------------------------------------

#: tests/minicourse/lesson16_spelling.fspy: the expanded replay of a
#: statement spelled two ways is refused, which is the lesson's point
#: (tasks.org, aida-negation-spelling-in-unfolding).
KNOWN["refused"] |= {("lesson16_spelling.fspy", text, "TypeCheckRefused")
                     for text in ("p", "issue :P")}
#: Mechanism I: a supporter placed at a subtraction statement H - C has a
#: subtraction proof (Sonc) as its scion's root, which statement_of
#: (core/comp/labelled.py) does not count as a statement occurrence, so the
#: scaffold's issue has no label and evaluation refuses.
KNOWN["refused"] |= {(fixture, text, "EvaluationFailed")
                     for fixture, texts in (
                         ("anaphora_silent.fspy", ("issue :[!a:iota] ⊢ knight !a-~walks !a",)),
                         ("anaphora_two.fspy", ("issue :[!a:iota, !b:iota] ⊢ farmer !a-~donkey !b",
                                                "issue :[?c:iota, ?d:iota] ⊢ farmer ?c-~donkey ?d")),
                         ("beat_lattice.fspy", ("issue :beat peter conrad-~beat conrad conrad",)),
                         ("donkey.fspy", ("issue :[?u:iota, ?v:iota] ⊢ farmer ?u-~donkey ?v",
                                          "issue :[?u:iota, ?v:iota] ⊢ farmer ?u-~donkey ?v-~has ?u ?v",
                                          "issue :[?x:iota, ?y:iota] ⊢ farmer ?x-~donkey ?y",
                                          "issue :[?x:iota, ?y:iota] ⊢ bite ?x ?y")))
                     for text in texts}


def _shown_targets(prover):
    """(text, Target) for every argument with an edge and every statement of
    the document graph but witness obligations.  A statement is written as
    the graph shows it (with its context), its key added where two
    statements show alike."""
    graph = prover.graph
    found = [(name, Target("argument", name))
             for name in prover.arguments if argument_edge(graph, name) is not None]
    statements = [(key, side) for key, side in graph.statements() if not key.startswith(WITNESS)]
    shown = {statement: graph.shown(*statement) for statement in statements}
    alike = Counter((prop, side) for (key, side), prop in shown.items())
    for key, side in statements:
        prop = shown[(key, side)]
        if alike[(prop, side)] > 1:
            prop = f"{prop} = {key}"
        text = f"issue :{prop}" if side == "term" else f"issue {prop}:"
        found.append((text, Target("issue", text, (key, side))))
    return found


def _root_alone(nf) -> bool:
    """Whether a normal form is a single site, possibly eta-expanded
    (mu a.<site || a>, or its dual)."""
    if isinstance(nf, Mu) and isinstance(nf.context, ID) and nf.context.name == nf.id.name:
        nf = nf.term
    elif isinstance(nf, Mutilde) and isinstance(nf.term, DI) and nf.term.name == nf.di.name:
        nf = nf.context
    return isinstance(nf, SITES)


def _sites(term):
    stack = [term]
    while stack:
        node = stack.pop()
        if isinstance(node, SITES):
            yield node
        stack.extend(child for child in vars(node).values() if isinstance(child, ProofTerm))


def _has_unlabelled_site(term, sigma) -> bool:
    return any(statement is None or sigma.get(statement) is None
               for statement in map(statement_of, _sites(term)))


def _presumed(issue, graph, term) -> bool:
    """Whether the issue is presumed: a presumption marker in the graph, or
    a presumption site of the issue's statement in the unfolded term (a
    presumption the graph turned into an edge, such as the sort node's
    for a ! parameter)."""
    return ("presumption" in graph.defaults.get(issue, ())
            or any(isinstance(site, (Deleg, Geled)) and statement_of(site) == issue
                   for site in _sites(term)))


@lru_cache(maxsize=None)
def findings(script):
    """The violations of every check for one fixture: {check: {(fixture,
    target, where)}}, where is "skeptical", "witness N" or, for a refusal,
    the refusal's class.  None if no debate of the fixture is evaluated."""
    name = Path(script).name
    found = {check: set() for check in CHECKS}
    evaluated = 0
    prover = setup_prover()
    svc = Service.of(prover)
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            svc.check(Path(script).read_text())
            for text, target in _shown_targets(prover):
                try:
                    skeptical = svc.evaluate(target, mode="skeptical")
                    witnesses = svc.evaluate(target, mode="credulous", witness="all")
                    term = svc.issue_term(target, want_term=True).term
                except LogicRefused:
                    continue                  # lj: debates are classical
                except LabellerMissing:
                    raise
                except Exception as e:
                    found["refused"].add((name, text, type(e).__name__))
                    continue
                evaluated += 1
                issue = svc.issue_term(target, want_term=False).issue
                presumed = _presumed(issue, skeptical.graph, term)
                runs = [("skeptical", skeptical.normal_form, skeptical.nf_class, skeptical.sigma)]
                runs += [(f"witness {number}", nf, cls, sigma)
                         for number, nf, cls, sigma in witnesses.results]
                for where, nf, cls, sigma in runs:
                    label = sigma.get(issue)
                    if label == "IN" and cls != "value":
                        found["IN => value"].add((name, text, where))
                    if cls == "value" and label != "IN":
                        found["value => IN"].add((name, text, where))
                    if label == "IN" and not presumed and _root_alone(nf):
                        found["bare root"].add((name, text, where))
                if _has_unlabelled_site(term, skeptical.sigma):
                    found["unlabelled site"].add((name, text, "skeptical"))
    finally:
        prover.close()
    return found if evaluated or found["refused"] else None


def _ids(path):
    return str(Path(path).relative_to(TESTS))


def _compare(script, check):
    try:
        found = findings(script)
    except LabellerMissing:
        pytest.skip("adf-bdd is not installed")
    if found is None:
        pytest.skip("no debate of this fixture is evaluated (refused in lj, or none)")
    name = Path(script).name
    known = {k for k in KNOWN[check] if k[0] == name}
    new, gone = sorted(found[check] - known), sorted(known - found[check])
    assert not new and not gone, (
        f"{check}: {len(new)} new, {len(gone)} known but no longer found\n"
        + "".join(f"  new:  {k}\n" for k in new)
        + "".join(f"  gone: {k}\n" for k in gone))


@pytest.mark.parametrize("script", FIXTURES, ids=_ids)
def test_an_issue_in_under_the_witness_evaluates_to_a_value(script):
    _compare(script, "IN => value")


@pytest.mark.parametrize("script", FIXTURES, ids=_ids)
def test_a_value_has_its_issue_in(script):
    _compare(script, "value => IN")


@pytest.mark.parametrize("script", FIXTURES, ids=_ids)
def test_an_issue_in_keeps_its_derivation_unless_presumed(script):
    _compare(script, "bare root")


@pytest.mark.parametrize("script", FIXTURES, ids=_ids)
def test_every_site_of_the_term_has_a_label(script):
    _compare(script, "unlabelled site")


@pytest.mark.parametrize("script", FIXTURES, ids=_ids)
def test_refusals_are_the_known_ones(script):
    _compare(script, "refused")
