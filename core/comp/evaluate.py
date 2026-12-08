"""Label-guided evaluation of debate terms (M6 of
propositional-fragment-plan.org; Layer 4 of call-by-onus.org).

The pipeline is the corrected Layer-4 picture: the debate term is compiled
(M3) and labelled (M4) *first*; evaluation is then plain reduction, with
the witness labelling sigma resolving exactly the critical pairs that the
support/attack scaffolds are.

A scaffold is the exposure  mu alpha:A.< t || [A:] >  with the slot
filled by an alternative between two contexts (COMMA 2026, Definitions
Support and Attack; mirrored on the context side):

    support:  mu alpha.< t || mu'beta.< mu _.<beta||alpha> || mu'_.<t2||alpha> > >
    attack:   mu alpha.< t || mu'beta.< mu _.<beta||e2>    || mu'_.<beta||alpha> > >

The inner command is the critical pair < Mu(affine) || Mutilde(affine) >:
on the term side (mu<) keeps the original at a support and defeats it at
an attack, (>mu) the reverse - credulous is uniformly CBN there and
skeptical uniformly CBV; the context side is the mirror.  The outer pair
< t || mu'beta.c > is resolved together with the inner one (beta := t),
so no scaffold residue reaches the base strategy.  The legacy M3 shapes
the term-level verbs still build are recognised too (debate_graph.py).

Evaluation has two phases, as the paper's call-by-onus: first the
strict phase on the term (core/dc/strict.py: a scaffold whose one wing
is strict in the debate and the other is not is decided by strictness;
this is where a sprung trap - Peirce's law - becomes a closed proof),
then sigma for every scaffold strictness delayed.  The issue graph the
labelling runs on is the framework of the term plus the strict edges
the term contributes, so sigma never contradicts a strict decision.

``resolve_scaffolds`` applies the choice sigma dictates at every scaffold
(the discarded wing's binder is affine by construction - the M8 side
condition of the critique - and the eta step afterwards is valid exactly
when the catch variable is uncaught, which is checked, not assumed).  The
result is fully normalized (normalize_strong: the four standard rules
under a fixed leftmost-outermost congruence order) under the base
strategy and classified by the spec-derived NF classifier.

Which sigma (the witness-labelling discipline, tasks.org
aida-credulous-witness-labelling, replacing the earlier per-scaffold
policy):

    semantics S in {grounded, complete, preferred, stable}; the default
    for evaluation is stable (``DEFAULT_SEMANTICS``; the author, 2026-11-13
    and 2026-12-08, tasks.org aida-default-semantics-not-preferred).  A
    caller passes ``semantics=None`` for the default; where no stable
    labelling exists (an odd cycle) the default falls back to grounded,
    with a warning, while an explicitly named stable is refused.  Pass a
    dict as ``resolved`` to learn which semantics was used.

    credulous : sigma := a labelling of S in which the ISSUE (the
                debate's root statement) is IN.  Which one only affects
                the normal form (which supporters and presumptions
                survive), never the verdict.  By default the first such
                labelling in the canonical numbering `label ARG S`
                prints; ``witness=N`` picks labelling N of that numbering
                (refused if its issue is not IN); ``evaluate_witnesses``
                evaluates under every one.  Under a two-valued semantics
                every scaffold is then decided by sigma and no tiebreak
                is used.  If no labelling of S makes the issue IN, the
                issue is credulously rejected: sigma := grounded and the
                residue is resolved skeptically - it must NOT be resolved
                with the credulous tiebreak, which is exactly the unsound
                local policy (see TestLocalPolicyWasUnsound).
    skeptical : sigma := the statement-wise intersection of all labellings
                of S (UNDEC where they disagree); residue resolved
                skeptically.

Wing choice at a scaffold (site of proposition A) is decided by the
scion's STATUS: IN iff the scion's target statement is IN and everything
it rests on stands IN in the term, OUT iff something is OUT, UNDEC
otherwise.  Consulting the target statement alone was unsound: Q[t] IN
says some derivation of Q is live, not that this supporter's is
(aida-supporter-derivation-status, 2026-09-16).  What the scion rests on
is judged by what it stands for in the term, not by its statement's
label (core/comp/standing.py; tasks.org, aida-judge-by-what-it-stands-for,
2026-10-16): a nested debate by how it comes out there, a scaffold's b by
the original it binds - a root obligation of the debate being decided
is unmet - and labels only for presumptions and for variables captured
by an argument's own binder.  sigma is still written into the term first
(core/comp/labelled.py): the labels give the target, the presumptions
and the discharge.  ``derivation_status`` reads a graph's records against
a labelling (the witness's favour check).  The UNDEC rows are the
tiebreak, reached only when the status is undecided:

    supporter IN            -> keep scion        attacker IN   -> keep attack wing
    supporter OUT           -> keep ORIG         attacker OUT  -> keep ORIG
    supporter UNDEC         -> ORIG              attacker UNDEC-> attack wing

What a credulous witness leaves UNDEC it does not accept, so it is
resolved as in skeptical mode: the witness alone makes the credulous
choices, and under grounded semantics credulous evaluation is skeptical
evaluation (the author, 2026-10-16; tasks.org,
aida-credulous-tiebreak-grounded).  The old credulous tiebreak - an UNDEC
supporter kept, an UNDEC attack dropped - is the option
``undecided="credulous"`` (``UNDECIDED``; `undecided credulous` in the
CLI); it can return a value whose term keeps a derivation the witness
does not accept, or OPEN where skeptical evaluation gives a value.

Before normalisation the labels are discharged: every site is named by
its label and is a delegation iff it is IN (an obligation labelled IN:
the onus is now on the opponent), an obligation otherwise (a delegation
not IN was not established under the mode); every other label is
dropped.  The class then reads: an exception if an uncaught clash
remains, else a value iff every remaining site is IN.

What a defeated site holds: mu alpha.< t || e2 > - the original facing
the winning refutation under an affine binder, the paper's abort
("uncatchable exception").  When the original was a bare obligation this
is the clash < ?g || e2 > the legacy shapes always left.  classify_nf
reports a term containing an uncatchable clash as an exception; a clash
nested under an axiom head is not propagated by the standard rules
(task aida-abort-propagation), the classifier sees it anyway.
"""

import logging

from core.ac.ast import (
    ProofTerm, Mu, Mutilde, Lamda, Admal, ID, DI,
    first_order_node, FirstOrderNotSupported,
)
from core.comp.standing import Standing, OWN, ROOT, IN, _binder as _binder_name
from core.comp.adf_label import (
    grounded_labels, labellings, intersection_labelling, SEMANTICS,
)
from core.comp.labelled import label_term, label_in_place, discharge_labels
from core.comp.oracle_terms import (
    normalize_strong, classify_nf, _occurs, check_conservativity,
)
from core.dc.debate_graph import (
    DebateGraph, canonical_prop, compile_debate, _match_scaffold, Match,
    DebateCompileError, binder_statements, scion_record, scaffold_parts,
)
from core.dc.cite import binder_names
from core.dc.instances import IssueResolver, Stub, issue_graph
from core.logging_util import TRACE, artifact
from core.dc.strict import (
    strict_resolve, compile_issue, document_issue_graph, issue_strict_edges,
    keep_orig as _keep_orig, keep_scion_support as _keep_scion_support,
    keep_attack_wing as _keep_attack_wing,
)


logger = logging.getLogger(__name__)


def _show(statement, prop=None) -> str:
    """``Prop[t]`` / ``Prop[c]`` for a log line; the canonical key is the
    fallback when the caller has no surface spelling."""
    key, side = statement
    return f"{prop or key}[{side[0]}]"


class EvaluationRefused(DebateCompileError):
    """A case the fragment evaluator does not decide; refuse, never guess."""


_MODES = ("skeptical", "credulous")

#: What sigma does with a scaffold whose status a credulous witness leaves
#: UNDEC (tasks.org, aida-credulous-tiebreak-grounded; the author,
#: 2026-10-16).  "witness" (default): the witness does not accept it, so
#: it is resolved as in skeptical mode - the witness alone makes the
#: credulous choices.  "credulous": the old tiebreak (keep an UNDEC
#: supporter, drop an UNDEC attack), which can manufacture acceptance the
#: witness does not give.  Evaluation has more degrees of freedom than the
#: labelling; this option names one of them.
UNDECIDED = ("witness", "credulous")


def _tiebreak(tiebreak: str, undecided: str) -> str:
    """The tiebreak sigma uses: a credulous witness's UNDEC residue is
    resolved skeptically unless ``undecided`` is "credulous"."""
    if undecided not in UNDECIDED:
        raise ValueError(f"undecided must be one of {UNDECIDED}, got {undecided!r}")
    return "credulous" if tiebreak == "credulous" and undecided == "credulous" else "skeptical"

#: Compare every label sigma reads off the term with the labelling it was
#: written from.  Off: sigma consults only the term.  The comparison ran on
#: the whole suite when labelled terms came in (tasks.org,
#: aida-labelled-sites-delegation-rewrite) and stays a test
#: (tests/test_labelled_terms.py).
CHECK_LABELS = False


def _wing_choice(role: str, label: str, mode: str) -> str:
    """"scion" or "orig" per the table in the module docstring."""
    if role == "supporter":
        if label == "IN":
            return "scion"
        if label == "OUT":
            return "orig"
        return "scion" if mode == "credulous" else "orig"
    if role == "attacker":
        if label == "IN":
            return "scion"
        if label == "OUT":
            return "orig"
        return "orig" if mode == "credulous" else "scion"
    raise EvaluationRefused(f"Unknown scaffold role {role!r}")


def derivation_status(records, labels=None) -> str:
    """The status of a scion's OWN derivation under sigma, read off the
    edge records the compiler builds for it (``scion_record``), one per
    alternative derivation:

    IN    iff some alternative has its target statement and every one of
          its sources IN;
    OUT   iff every alternative has its target or some source OUT;
    UNDEC otherwise.

    The sources are the ones the graph has for that edge - open sites,
    lambda subarguments, and whatever absorbed subarguments contributed.
    This is the statement-level labelling read at edge level; the target
    label alone says that *some* derivation of the statement is live,
    not that this one is (tasks.org, aida-supporter-derivation-status).

    Without ``labels`` the labels are read off the records, i.e. off the
    labelled term the records were compiled from (core/comp/labelled.py):
    that is how sigma decides a scaffold.  With ``labels`` (a labelling)
    they are looked up there - for a graph's records, which have no term
    (the witness's favour check).
    """
    statuses = []
    for record in records:
        if labels is None:
            found = [record.target_label] + [s.label for s in record.sources]
        else:
            found = [labels.get((record.target_key, record.target_side))]
            found += [labels.get((s.key, s.side)) for s in record.sources]
        if any(label is None for label in found):
            raise EvaluationRefused(
                f"No label for a source of the scion '{record.name}'; the "
                f"labelling and the term disagree about the debate's shape."
            )
        if all(label == "IN" for label in found):
            statuses.append("IN")
        elif any(label == "OUT" for label in found):
            statuses.append("OUT")
        else:
            statuses.append("UNDEC")
    if "IN" in statuses:
        return "IN"
    if all(s == "OUT" for s in statuses):
        return "OUT"
    return "UNDEC"


def resolve_scaffolds(body: ProofTerm, labels, mode: str, strict_names=(),
                      trace=None, stubs=None, check_labels=None, force=True) -> ProofTerm:
    """Replace every scaffold by its sigma-chosen wing, innermost-last.

    The body is labelled first (``label_term``, core/comp/labelled.py) and
    every decision reads the labelled term, not ``labels``: the scion's
    conclusion is the label of its root, its sources those of its sites,
    captured variables and lambda subarguments.  The result is the
    labelled resolved term; ``discharge_labels`` turns its labels into
    site names and kinds before normalisation.  ``check_labels`` also
    compares every label read with ``labels`` (``record_label_mismatches``);
    None means ``CHECK_LABELS``.

    ``mode`` is the TIEBREAK for statements ``labels`` leaves UNDEC; the
    choice of ``labels`` itself is ``witness_labelling``'s job.
    ``strict_names`` lets the matcher recognise the primitive contrariness
    term.  ``trace``, if a list, receives (statement, label) for every
    scaffold consulted - tests use it to check that under a two-valued
    witness no tiebreak was needed.

    ``stubs`` (an ``IssueResolver``, core/dc/instances.py) makes this work
    on the strict-resolved root of a shared debate: a stub stands for a
    resolved instance of a sub-debate and is written out, one level, only
    when the walk reaches it - that is, only inside a wing it keeps.  To
    decide a scaffold the scion is read as the compiler reads it, a stub
    being a source of its statement (``IssueResolver.for_record``).

    ``force`` (on by default: today's behaviour) commits every scaffold to
    one wing.  Off (the author 2026-11-25, tasks.org
    aida-evaluation-answer-selection), a scaffold with more than one IN
    supporter - its scion IN and its original standing IN too, which in a
    stack means another alternative below it - or more than one IN attacker
    stays in the term undecided; both its wings are resolved inside.  How
    such a scaffold shows and is classed is deferred (``classify_nf`` as
    today)."""
    if mode not in _MODES:
        raise ValueError(f"mode must be one of {_MODES}, got {mode!r}")
    strict_names = set(strict_names or ())
    if check_labels is None:
        check_labels = CHECK_LABELS
    used = binder_names(body) if stubs is not None else None
    # What each expression stands for in the term (core/comp/standing.py;
    # tasks.org, aida-judge-by-what-it-stands-for): a scaffold is decided by
    # the standing of its scion, not by the labels of the statements it
    # rests on.  ``senv`` maps the variables in scope to what they stand for.
    standing = Standing(mode, strict_names, stubs, labels)

    def walk(node, env, senv):
        if stubs is not None and isinstance(node, Stub):
            # the labelling pass reaches a sub-debate when it is written out
            return walk(label_in_place(stubs.open(node, used), labels), env, senv)
        if not isinstance(node, ProofTerm):
            return node
        match = _match_scaffold(node, strict_names)
        if match is not None:
            role, site_side, prop, orig, scion_raw, alt, scion_kind = match
            if stubs is not None:
                read = Match(role, site_side, prop, orig,
                             label_in_place(stubs.for_record(scion_raw), labels), alt, scion_kind)
                read.legacy, read.beta = match.legacy, match.beta
                records = scion_record(read, env, strict_names)
            else:
                records = scion_record(match, env, strict_names)
            statement = (records[0].target_key, records[0].target_side)
            if records[0].target_label is None:
                raise EvaluationRefused(
                    f"No label for scaffold issue {statement} in the term; the "
                    f"labelling and the term disagree about the debate's shape."
                )
            if check_labels:
                wrong = record_label_mismatches(records, labels)
                if wrong:
                    raise EvaluationRefused(
                        f"The labelled term disagrees with the labelling at {wrong[:3]}.")
            status, _s_orig, choice, _whole = standing.scaffold(match, senv)
            if trace is not None:
                trace.append((statement, status))
            if not force and status == IN and _more_than_one_in(role, orig, _s_orig, senv):
                logger.debug("sigma: %s %s has more than one IN %s -> left undecided (force off)",
                             role, _show(statement, prop), role)
                kept = {**senv, alt: ROOT}
                (o_parent, o_slot), (s_parent, s_slot) = scaffold_parts(node, match)
                setattr(o_parent, o_slot, walk(getattr(o_parent, o_slot), env, kept))
                setattr(s_parent, s_slot, walk(getattr(s_parent, s_slot), env, kept))
                # normalisation steps inside the two wings only, so the
                # scaffold reaches the normal form undecided (oracle_terms,
                # ``_step_anywhere``)
                node.undecided = ((o_parent, o_slot), (s_parent, s_slot))
                return node
            if logger.isEnabledFor(logging.DEBUG):
                kept = ("original" if choice == "orig"
                        else ("supporter" if role == "supporter" else "attacker (the clash)"))
                # Which wing is thrown away, and what goes with it.  Resolution
                # recurses only into the wing it keeps, so every scaffold inside
                # the other one is never consulted - that is how a whole debate
                # can collapse to a single site in one decision.
                dropped = None
                if role == "supporter":
                    dropped = ("supporter", scion_raw) if choice == "orig" else ("original", orig)
                elif choice == "orig":
                    dropped = ("attacker", scion_raw)   # attacker wins -> the clash keeps both
                inside = _count_scaffolds(dropped[1], strict_names) if dropped else 0
                logger.debug("sigma: %s %s is %s -> keep the %s%s%s",
                             role, _show(statement, prop), status, kept,
                             " (%s tiebreak)" % mode if status == "UNDEC" else "",
                             "" if dropped is None else
                             ", dropping the %s%s" % (
                                 dropped[0],
                                 " and the %d scaffold(s) inside it" % inside if inside else ""))
            # a rewrite builds new wrappers: label them like the rest.  The
            # scaffold's alt, where the kept wing still uses it, stands for
            # the captured root of the contrary.
            kept = {**senv, alt: ROOT}
            if choice == "orig":
                return walk(label_in_place(_keep_orig(node, orig, alt), labels), env, kept)
            if role == "supporter":
                return walk(label_in_place(_keep_scion_support(node, scion_raw, alt), labels), env, kept)
            return walk(label_in_place(_keep_attack_wing(node, match), labels), env, kept)
        inner = {**env, **binder_statements(node)}
        sinner = senv
        if isinstance(node, (Mu, Mutilde, Lamda, Admal)):
            name = _binder_name(node)
            if senv.get(name) is not ROOT:
                sinner = {**senv, name: OWN}
        for slot in ("term", "context"):
            child = getattr(node, slot, None)
            if isinstance(child, ProofTerm):
                setattr(node, slot, walk(child, inner, sinner))
        return node

    def _more_than_one_in(role, orig, s_orig, senv):
        if role == "supporter":
            return s_orig == IN
        inner = _match_scaffold(orig, strict_names)
        return (inner is not None and inner[0] == "attacker"
                and standing.scaffold(inner, senv)[0] == IN)

    return walk(label_term(body, labels), {}, {})


def record_label_mismatches(records, labels) -> list:
    """[(statement, label in the term, label in ``labels``)] for every
    statement of the records whose label in the term differs from the
    labelling's - empty when the labelled term and the labelling agree."""
    wrong = []
    for record in records:
        pairs = [((record.target_key, record.target_side), record.target_label)]
        pairs += [((s.key, s.side), s.label) for s in record.sources]
        for statement, found in pairs:
            if found != labels.get(statement):
                wrong.append((statement, found, labels.get(statement)))
    return wrong


def _count_scaffolds(node, strict_names) -> int:
    """Scaffolds in a subterm: what a dropped wing takes with it."""
    if not isinstance(node, ProofTerm):
        return 0
    found = 1 if _match_scaffold(node, strict_names) is not None else 0
    for slot in ("term", "context"):
        found += _count_scaffolds(getattr(node, slot, None), strict_names)
    return found


def issue_of(body: ProofTerm):
    """The debate's issue: the root statement (proposition, side)."""
    if isinstance(body, Mu):
        return (canonical_prop(body.prop), "term")
    if isinstance(body, Mutilde):
        return (canonical_prop(body.prop), "context")
    raise EvaluationRefused(
        f"Cannot read the issue off a {type(body).__name__} root; expected a mu/mu' binder."
    )


#: The semantics evaluation ranges over when the caller names none.
DEFAULT_SEMANTICS = "stable"


def _candidates(graph, semantics, resolved=None):
    """The labellings evaluation ranges over.  ``semantics`` None is the
    default: stable, or grounded with a warning where no stable labelling
    exists; a named semantics without labellings is refused.  The
    semantics used is written to ``resolved["semantics"]`` if given."""
    if semantics is None:
        semantics = DEFAULT_SEMANTICS
        candidates = labellings(graph, semantics)
        if not candidates:
            logger.warning("No %s labelling exists for this debate (an odd cycle); evaluating "
                           "under grounded instead, the default's fallback. Name a semantics "
                           "to choose another.", semantics)
            semantics = "grounded"
            candidates = labellings(graph, semantics)
    else:
        if semantics not in SEMANTICS:
            raise ValueError(f"semantics must be one of {SEMANTICS}, got {semantics!r}")
        candidates = labellings(graph, semantics)
        if not candidates:
            raise EvaluationRefused(
                f"No labelling exists under {semantics} semantics for this debate; "
                f"choose another semantics."
            )
    if resolved is not None:
        resolved["semantics"] = semantics
    return semantics, candidates


def accepting_witnesses(graph, issue, semantics=None, resolved=None):
    """[(number, sigma)] for every labelling of ``semantics`` (None: the
    default) with the issue IN, numbered as `label ARG semantics` numbers
    them (1-based)."""
    _, candidates = _candidates(graph, semantics, resolved)
    return [(i, sigma) for i, sigma in enumerate(candidates, 1) if sigma.get(issue) == "IN"]


def witness_labelling(graph, issue, mode: str, semantics=None,
                      witness=None, favour=None, resolved=None):
    """Choose sigma per the module docstring.  Returns (sigma, tiebreak).

    ``witness``: None for the default choice, or the 1-based number of a
    labelling in the canonical numbering (credulous mode only).
    ``favour``: the document edge of the argument a term was unfolded for
    (aida-unfold-entrypoints).  Credulous mode then prefers the first
    accepting labelling in which that argument's own derivation is IN (its
    target and every source), and says so when there is none.  The edge,
    not its name, because the issue graph may rename it
    (``fold_occurrences``)."""
    if mode not in _MODES:
        raise ValueError(f"mode must be one of {_MODES}, got {mode!r}")
    shown = _show(issue, graph.nodes.get(issue[0]))
    semantics, candidates = _candidates(graph, semantics, resolved)
    if mode == "skeptical":
        if witness is not None:
            raise EvaluationRefused(
                "A witness number only applies to credulous evaluation; "
                "skeptical evaluation uses the intersection of all labellings."
            )
        logger.debug("witness: skeptical over %d %s labelling(s)", len(candidates), semantics)
        return intersection_labelling(candidates), "skeptical"
    if witness is not None:
        if not 1 <= witness <= len(candidates):
            raise EvaluationRefused(
                f"Witness {witness} does not exist: {semantics} has "
                f"{len(candidates)} labelling(s); see `label` for the numbering."
            )
        sigma = candidates[witness - 1]
        if sigma.get(issue) != "IN":
            raise EvaluationRefused(
                f"Labelling {witness} does not accept the issue "
                f"({sigma.get(issue)}); a credulous witness must label it IN."
            )
        logger.debug("witness: [%d] of %d chosen explicitly (credulous, issue %s IN)",
                     witness, len(candidates), shown)
        return sigma, "credulous"
    if favour is not None:
        records = [favour]
        for number, sigma in enumerate(candidates, 1):
            if sigma.get(issue) == "IN" and derivation_status(records, sigma) == "IN":
                logger.debug("witness: [%d] of %d chosen, the first %s labelling accepting %s "
                             "in which '%s' is IN", number, len(candidates), semantics, shown,
                             favour.name)
                return sigma, "credulous"
        logger.info("No %s labelling accepts %s with '%s' IN; choosing as without favour.",
                    semantics, shown, favour.name)
    for number, sigma in enumerate(candidates, 1):
        if sigma.get(issue) == "IN":
            logger.debug("witness: [%d] of %d chosen, the first %s labelling accepting %s",
                         number, len(candidates), semantics, shown)
            return sigma, "credulous"
    # Credulously rejected: no extension accepts the issue.  Fall back to
    # the grounded labelling and resolve the residue skeptically - never
    # with the credulous tiebreak, which would manufacture acceptance.
    # INFO, not DEBUG: this contradicts the mode the caller asked for and
    # changes the answer, so it must be visible without raising the level.
    logger.info("No %s labelling accepts %s; evaluating against the grounded "
                "labelling, resolved skeptically.", semantics, shown)
    return grounded_labels(graph), "skeptical"


def evaluate_debate(
    body: ProofTerm,
    name: str,
    *,
    strict_names=None,
    strict_kinds=None,
    mode: str = "skeptical",
    base: str = "cbn",
    semantics=None,
    witness=None,
    favour=None,
    source=None,
    undecided: str = "witness",
    force: bool = True,
    resolved=None,
):
    """Compile, label, choose the witness sigma, resolve, normalize,
    classify.

    Returns (normal_form, nf_class, sigma, graph).  ``base`` is the
    strategy for critical pairs sigma does not decide; ``semantics`` the
    labelling semantics the modes range over; ``witness`` the number of
    the credulous witness to use (default: the first accepting one);
    ``favour`` the argument whose derivation a credulous witness should
    accept if it can (``witness_labelling``); ``source`` the graph the issue
    graph is taken from (``_compile_for_evaluation``).
    """
    graph = _compile_for_evaluation(body, name, strict_names, strict_kinds, source)
    issue = issue_of(body)
    logger.debug("evaluate: '%s' on %s (%s, %s, base %s)",
                 name, _show(issue, graph.nodes.get(issue[0])), mode,
                 semantics or f"default ({DEFAULT_SEMANTICS})", base)
    sigma, tiebreak = witness_labelling(graph, issue, mode, semantics, witness, favour, resolved)
    normal_form = _evaluate_under(body, name, sigma, _tiebreak(tiebreak, undecided),
                                  strict_names, base, force=force)
    nf_class = classify_nf(normal_form)
    logger.debug("evaluate: '%s' is %s; the issue %s is %s", name, nf_class.upper(),
                 _show(issue, graph.nodes.get(issue[0])), sigma.get(issue))
    return normal_form, nf_class, sigma, graph


def evaluate_witnesses(
    body: ProofTerm,
    name: str,
    *,
    strict_names=None,
    strict_kinds=None,
    base: str = "cbn",
    semantics=None,
    source=None,
    undecided: str = "witness",
    force: bool = True,
    resolved=None,
):
    """Credulous evaluation under every accepting witness.

    Returns (results, graph) with results = [(number, normal_form,
    nf_class, sigma)] for each labelling of ``semantics`` whose issue is
    IN, in the canonical numbering; empty if the issue is credulously
    rejected.  The verdict is the same for all (a value); the normal
    forms differ in which supporters and presumptions survive.
    """
    graph = _compile_for_evaluation(body, name, strict_names, strict_kinds, source)
    results = []
    for number, sigma in accepting_witnesses(graph, issue_of(body), semantics, resolved):
        nf = _evaluate_under(body, name, sigma, _tiebreak("credulous", undecided),
                             strict_names, base, force=force)
        results.append((number, nf, classify_nf(nf), sigma))
    return results, graph


def _compile_for_evaluation(body, name, strict_names, strict_kinds, source=None):
    """The issue graph: with a ``source`` graph (the document's, or a
    debate's scope), the part of it reachable from the issue plus the
    strict edges the term contributes (``document_issue_graph``); without
    one, the framework compiled from the term plus those strict edges
    (``compile_issue``, the reference until the generalisation lands;
    tasks.org, aida-discuss-issue-graph-from-document)."""
    if source is not None:
        return document_issue_graph(source, issue_of(body),
                                    issue_strict_edges(body, name, strict_names), name)
    return compile_issue(body, name, strict_names=strict_names, strict_kinds=strict_kinds)


def _evaluate_under(body, name, sigma, tiebreak, strict_names, base, force=True):
    """The paper's two phases: strictness on the term first (strict
    redundancy and defeat), sigma for what it delays."""
    verbose = logger.isEnabledFor(logging.DEBUG)
    if verbose:
        from pres.gen import pres_tree
        artifact(logger, "evaluate: the term going in", pres_tree(body))
        artifact(logger, "evaluate: the witness labelling sigma",
                 "  ".join(f"{_show(st)}={v}" for st, v in sigma.items()) or "empty")
    # Phase 1: strictness on the term.  NOTE this is the SECOND strict_resolve
    # of an evaluation - compile_issue ran one to collect the strict edges and
    # threw the rewritten term away (tasks.org, aida-pipeline-logging).
    strict_trace = []
    strict_body, _ = strict_resolve(body, strict_names or (), trace=strict_trace)
    if verbose:
        from pres.gen import pres_tree
        artifact(logger, "evaluate: the labelled term", pres_tree(label_term(strict_body, sigma)))
    # Phase 2: sigma decides what strictness delayed, reading the labelled term.
    sigma_trace = []
    resolved = resolve_scaffolds(strict_body, sigma, tiebreak, strict_names=strict_names,
                                 trace=sigma_trace, force=force)
    # The labels are discharged into the sites before normalisation.
    resolved = discharge_labels(resolved)
    logger.debug("evaluate: '%s' - %d scaffold(s) decided by strictness, %d by sigma "
                 "(%s tiebreak, base %s)",
                 name, len(strict_trace), len(sigma_trace), tiebreak, base)
    if verbose:
        from pres.gen import pres_tree
        artifact(logger, "evaluate: the term after both phases, going into normalisation",
                 pres_tree(resolved))
    normal_form = normalize_strong(resolved, strategy=base)
    check_conservativity(body, normal_form, operation=f"evaluate_debate('{name}')")
    return normal_form


# ---------------------------------------------------------------------------
# Evaluation from the shared debate (tasks.org, aida-shared-subarguments,
# stage 4): the same pipeline without unfolding the debate first.
# ---------------------------------------------------------------------------

def evaluate_shared(
    shared,
    name: str,
    *,
    strict_names=None,
    strict_kinds=None,
    mode: str = "skeptical",
    base: str = "cbn",
    semantics=None,
    witness=None,
    favour=None,
    source=None,
    undecided: str = "witness",
    force: bool = True,
    resolved=None,
):
    """``evaluate_debate`` for a ``SharedDebate`` (core/dc/share.py): what
    ``evaluate_debate(shared.expand(), ...)`` returns, up to the names of
    binders and sites, without building the expanded term.

    The issue graph and the strict phase are computed one instance of a
    sub-debate at a time (core/dc/instances.py); sigma then decides the
    scaffolds strictness delayed, top-down from the issue, and a cited
    sub-debate is written out only inside a wing that is kept.  What is
    normalised is therefore the resolved term, whose size is that of the
    answer, not of the debate.  ``evaluate_debate`` on the unfolded term is
    the reference this is tested against.  ``source``: as for
    ``evaluate_debate``.
    """
    resolver = IssueResolver(shared, strict_names, strict_kinds)
    graph = _shared_issue_graph(resolver, name, source)
    issue = shared.statement
    logger.debug("evaluate: '%s' on %s (%s, %s, base %s)",
                 name, _show(issue, graph.nodes.get(issue[0])), mode,
                 semantics or f"default ({DEFAULT_SEMANTICS})", base)
    sigma, tiebreak = witness_labelling(graph, issue, mode, semantics, witness, favour, resolved)
    normal_form = _evaluate_shared_under(resolver, name, sigma, _tiebreak(tiebreak, undecided), base,
                                         force=force)
    nf_class = classify_nf(normal_form)
    logger.debug("evaluate: '%s' is %s; the issue %s is %s", name, nf_class.upper(),
                 _show(issue, graph.nodes.get(issue[0])), sigma.get(issue))
    return normal_form, nf_class, sigma, graph


def evaluate_witnesses_shared(
    shared,
    name: str,
    *,
    strict_names=None,
    strict_kinds=None,
    base: str = "cbn",
    semantics=None,
    source=None,
    undecided: str = "witness",
    force: bool = True,
    resolved=None,
):
    """``evaluate_witnesses`` for a ``SharedDebate``: credulous evaluation
    under every accepting witness.  The instances are resolved by
    strictness once and shared by all witnesses."""
    resolver = IssueResolver(shared, strict_names, strict_kinds)
    graph = _shared_issue_graph(resolver, name, source)
    results = []
    for number, sigma in accepting_witnesses(graph, shared.statement, semantics, resolved):
        nf = _evaluate_shared_under(resolver, name, sigma, _tiebreak("credulous", undecided), base,
                                    force=force)
        results.append((number, nf, classify_nf(nf), sigma))
    return results, graph


def _shared_issue_graph(resolver, name, source):
    """``_compile_for_evaluation`` on the shared route: the strict edges
    come from the resolved instances."""
    if source is not None:
        edges = resolver.strict_edges()
        logger.debug("strict: %d decision(s), %d strict edge(s) for '%s' over %d instance(s)",
                     len(resolver.decisions()), len(edges), name, len(resolver.instances))
        return document_issue_graph(source, resolver.shared.statement, edges, name)
    return issue_graph(resolver, name)


def _evaluate_shared_under(resolver, name, sigma, tiebreak, base, force=True):
    """The paper's two phases on the shared debate: strictness has decided
    each instance (``IssueResolver.resolve``), sigma decides what it
    delayed, opening a cited instance only where it is kept."""
    shared, strict_names = resolver.shared, resolver.strict_names
    verbose = logger.isEnabledFor(logging.DEBUG)
    if verbose:
        artifact(logger, "evaluate: the term going in", shared.to_text(tree=True))
        artifact(logger, "evaluate: the witness labelling sigma",
                 "  ".join(f"{_show(st)}={v}" for st, v in sigma.items()) or "empty")
    # Phase 1: strictness, per instance and memoised (the issue graph above
    # already needed it, so nothing is resolved twice).
    strict_body = resolver.resolve(resolver.root()).resolved
    if not isinstance(strict_body, (Mu, Mutilde)) and hasattr(strict_body, "number"):
        # A bare site: the eta wrapper every argument has, as unfolding
        # gives the issue (core/dc/unfold.py), so the issue reads off the root.
        key, side = shared.statement
        prop = shared.graph.nodes.get(key, key)
        strict_body = (Mu(ID("x1", prop), prop, strict_body, ID("x1", prop)) if side == "term"
                       else Mutilde(DI("x1", prop), prop, DI("x1", prop), strict_body))
    # Phase 2: sigma decides what strictness delayed.
    if verbose:
        from pres.gen import pres_tree
        artifact(logger, "evaluate: the labelled term", pres_tree(label_term(strict_body, sigma)))
    sigma_trace = []
    resolved = resolve_scaffolds(strict_body, sigma, tiebreak, strict_names=strict_names,
                                 trace=sigma_trace, stubs=resolver, force=force)
    # The labels are discharged into the sites: a site's name is its label,
    # so a sub-debate written out twice needs no renumbering.
    resolved = discharge_labels(resolved)
    logger.debug("evaluate: '%s' - %d scaffold(s) decided by strictness over %d instance(s), "
                 "%d by sigma (%s tiebreak, base %s)",
                 name, len(resolver.decisions()), len(resolver.instances), len(sigma_trace),
                 tiebreak, base)
    if verbose:
        from pres.gen import pres_tree
        artifact(logger, "evaluate: the term after both phases, going into normalisation",
                 pres_tree(resolved))
    normal_form = normalize_strong(resolved, strategy=base)
    # The debate of an issue always holds the issue's own site, so the
    # postcondition is vacuous here, as it is for the unfolded term.
    check_conservativity(shared.skeleton(shared.issue), normal_form,
                         operation=f"evaluate_shared('{name}')")
    return normal_form
