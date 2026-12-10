"""Type checking by Fellowship replay (the type oracle).

An unfolded debate term (core/dc/unfold.py) is only as sound as the
unfolding algorithm: if every argument in the document type-checks, the
term unfolded from them must type-check too.  The prover is the ground
truth for that.  ``typecheck`` regenerates Fellowship instructions from
the term, replays them as a fresh theorem (discarded afterwards), and
compares the proof term Fellowship reconstructs with the term we sent,
up to alpha-equivalence, site numbering and proposition spelling.

Every test that unfolds a fixture goes through this; the CLI does too
unless `typecheck off` is given (FSP_TYPECHECK=0 sets the default), a
switch for production runs where the replay's cost matters.

The session's route (``ProverWrapper.typecheck_route``), else ``ACDC_TYPECHECK_ROUTE``
(kernel/PLAN.md 4.4, M5, M9), chooses how: ``direct`` (the default since the cut-over: the
kernel checks the term itself, ``aida_kernel.check_direct``, and the sites it reports are
compared with the term's: no instructions, no second term), ``replay`` (the above), or
``shadow`` (both; the replay's answer is returned, and one route accepting where the other
refuses is recorded as in ``core/ac/kernel_tree.py``; for two refusals the pair of codes is
counted, not compared: G4 condition 6).
"""

import logging
import os
from copy import deepcopy
from itertools import count

from core.ac.ast import (
    ProofTerm, Mu, Mutilde, Lamda, Admal, Cons, Sonc,
    Goal, Laog, Deleg, Geled, ID, DI,
    LamdaFO, ConsFO, TermsPairFO, DestructTermsPairFO,
)
from core.ac.instructions import InstructionsGenerationVisitor
from core.comp.enrich import PropEnrichmentVisitor
from core.dc.argument import Argument
from core.dc.debate_graph import canonical_prop, _peel_eta
from core.logging_util import TRACE, artifact
from wrap.backends.record import note_result, note_sent_term
from wrap.prover import ProverError

logger = logging.getLogger(__name__)


class TypeCheckFailed(Exception):
    """Fellowship rejected the term, or reconstructed a different one."""


def shape(node) -> tuple:
    """Canonical form up to alpha-equivalence, site numbering (sites are
    numbered by traversal order) and proposition spelling (canonical)."""
    binders = count(0)
    sites = count(0)

    def prop(p):
        try:
            # the spelling, not the context a proposition stands in
            return canonical_prop(str(p)) if p else None
        except Exception:
            return p

    def walk(n, term_env, ctx_env):
        if n is None:
            return None
        if isinstance(n, DI):
            return ("di", term_env.get(n.name, ("free", n.name)))
        if isinstance(n, ID):
            return ("id", ctx_env.get(n.name, ("free", n.name)))
        if isinstance(n, Mu):
            i = next(binders); inner = dict(ctx_env); inner[n.id.name] = i
            return ("mu", prop(n.prop), walk(n.term, term_env, inner), walk(n.context, term_env, inner))
        if isinstance(n, Mutilde):
            i = next(binders); inner = dict(term_env); inner[n.di.name] = i
            return ("mutilde", prop(n.prop), walk(n.term, inner, ctx_env), walk(n.context, inner, ctx_env))
        if isinstance(n, Lamda):
            i = next(binders); inner = dict(term_env); inner[n.di.di.name] = i
            return ("lamda", prop(n.di.prop), walk(n.term, inner, ctx_env))
        if isinstance(n, Admal):
            i = next(binders); inner = dict(ctx_env); inner[n.id.id.name] = i
            return ("admal", prop(n.id.prop), walk(n.context, term_env, inner))
        if isinstance(n, Cons):
            return ("cons", walk(n.term, term_env, ctx_env), walk(n.context, term_env, ctx_env))
        if isinstance(n, Sonc):
            return ("sonc", walk(n.context, term_env, ctx_env), walk(n.term, term_env, ctx_env))
        # first order: the variable and the terms verbatim - the unfolder
        # keeps the names the argument wrote
        if isinstance(n, LamdaFO):
            return ("lamdafo", n.var, str(n.sort), walk(n.term, term_env, ctx_env))
        if isinstance(n, ConsFO):
            return ("consfo", str(n.fo_term), walk(n.context, term_env, ctx_env))
        if isinstance(n, TermsPairFO):
            return ("pairfo", str(n.witness), walk(n.term, term_env, ctx_env))
        if isinstance(n, DestructTermsPairFO):
            return ("destructfo", n.var, str(n.sort), walk(n.context, term_env, ctx_env))
        for cls, tag in ((Goal, "goal"), (Laog, "laog"), (Deleg, "deleg"), (Geled, "geled")):
            if isinstance(n, cls):
                return (tag, next(sites), prop(n.prop))
        raise ValueError(f"shape: unhandled node {type(n).__name__}")

    return walk(node, {}, {})


def leaf_annotation_mismatch(node, declarations=None):
    """The first variable leaf whose annotation is not the proposition of what it names, or None
    (DIVERGENCES D-03, decided by the author 2026-12-09, kernel/PLAN.md item 37: a wrong one is
    refused).  A leaf ``x:A`` names a binder of the term (``μ``, ``μ̃``, ``λ``, ``λ̄``: the
    binder's proposition) or, free, a declared theorem (a proof leaf) or denial (a refutation
    leaf).  Compared as ``shape`` compares propositions: up to bound names and the spelling of
    the derived connectives.  A leaf without an annotation, or naming nothing known, is left to
    the type check itself.  Returns ``(name, annotation, expected)``."""
    declarations = declarations or {}

    def same(a, b):
        try:
            return canonical_prop(str(a)) == canonical_prop(str(b))
        except Exception:
            return str(a) == str(b)

    def declared(name, kind):
        d = declarations.get(name)
        return d if d is not None and getattr(d, "kind", None) == kind else None

    stack = [(node, {}, {})]
    while stack:
        n, term_env, ctx_env = stack.pop()
        if n is None:
            continue
        if isinstance(n, DI):
            expected = term_env.get(n.name, declared(n.name, "prop"))
            if n.prop and expected is not None and not same(n.prop, expected):
                return n.name, str(n.prop), str(expected)
        elif isinstance(n, ID):
            expected = ctx_env.get(n.name, declared(n.name, "moxia"))
            if n.prop and expected is not None and not same(n.prop, expected):
                return n.name, str(n.prop), str(expected)
        elif isinstance(n, Mu):
            inner = {**ctx_env, n.id.name: n.prop}
            stack += [(n.term, term_env, inner), (n.context, term_env, inner)]
        elif isinstance(n, Mutilde):
            inner = {**term_env, n.di.name: n.prop}
            stack += [(n.term, inner, ctx_env), (n.context, inner, ctx_env)]
        elif isinstance(n, Lamda):
            stack.append((n.term, {**term_env, n.di.di.name: n.di.prop}, ctx_env))
        elif isinstance(n, Admal):
            stack.append((n.context, term_env, {**ctx_env, n.id.id.name: n.id.prop}))
        elif isinstance(n, (Cons, Sonc)):
            stack += [(n.term, term_env, ctx_env), (n.context, term_env, ctx_env)]
        elif isinstance(n, (LamdaFO, TermsPairFO)):
            stack.append((n.term, term_env, ctx_env))
        elif isinstance(n, (ConsFO, DestructTermsPairFO)):
            stack.append((n.context, term_env, ctx_env))
    return None


def shape_mismatch(sent, rebuilt, path=()):
    """Where two shapes first differ: (path, sent-subshape, rebuilt-subshape).

    ``path`` is the sequence of constructor slots walked to get there, e.g.
    ("mu", 2, "cons", 1), so a failure names a position in the term rather
    than only saying the two are different.  None when they agree.
    """
    if sent == rebuilt:
        return None
    if not (isinstance(sent, tuple) and isinstance(rebuilt, tuple)):
        return path, sent, rebuilt
    if not sent or not rebuilt or sent[0] != rebuilt[0]:
        return path, sent, rebuilt
    if len(sent) != len(rebuilt):
        return path, sent, rebuilt
    for i in range(1, len(sent)):
        found = shape_mismatch(sent[i], rebuilt[i], path + (sent[0], i))
        if found is not None:
            return found
    return path, sent, rebuilt


def _path_text(path) -> str:
    return "/".join(str(p) for p in path) or "the root"


def typecheck(prover, term: ProofTerm, name: str, conclusion: str, is_anti: bool,
              referents: str = None) -> ProofTerm:
    """Type-check ``term`` for ``conclusion`` on the route ``ACDC_TYPECHECK_ROUTE`` chooses
    (module docstring).  Returns the term Fellowship rebuilt (the term itself on the direct
    route); raises TypeCheckFailed."""
    route = getattr(prover, "typecheck_route", None) or os.environ.get("ACDC_TYPECHECK_ROUTE", "direct")
    wrong = leaf_annotation_mismatch(term, getattr(prover, "declarations", None))
    if wrong is not None:
        leaf, written, expected = wrong
        raise TypeCheckFailed(f"the leaf {leaf} is annotated {written}, but {leaf} stands for "
                              f"{expected} (a wrong annotation is refused, D-03)")
    if route == "replay":
        return _typecheck_replay(prover, term, name, conclusion, is_anti, referents)
    if route == "direct":
        return _typecheck_direct(prover, term, name, conclusion, is_anti, referents)
    if route == "shadow":
        return _typecheck_shadow(prover, term, name, conclusion, is_anti, referents)
    raise ValueError(f"ACDC_TYPECHECK_ROUTE must be replay, direct or shadow, not {route!r}")


def kernel_term(prover, term: ProofTerm) -> str:
    """The term the kernel checks (SPEC C.4): enriched as for the replay, printed, and written
    in the kernel's syntax as the recorder's sent terms are (``core/ac/kernel_syntax.py``)."""
    import warnings
    from core.ac.kernel_syntax import formulas_of, kernel_text
    from pres.gen import ProofTermGenerationVisitor

    quiet = logging.getLogger("core.comp.enrich")
    level = quiet.level
    quiet.setLevel(logging.WARNING)
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            body = PropEnrichmentVisitor(axiom_props=prover.declarations).visit(deepcopy(term))
    finally:
        quiet.setLevel(level)
    # the commands' formulas from the verbose printing; the term written from the tree itself
    # (reading the printed term back, as the recorder's path does, costs a Lark parse of the
    # whole term)
    verbose = ProofTermGenerationVisitor(verbose=True).visit(deepcopy(body)).pres
    return kernel_text(body, formulas_of(verbose))


def kernel_statement(prover, term: ProofTerm, name: str, conclusion: str, is_anti: bool,
                     referents: str = None) -> tuple:
    """The statement line and the term the kernel checks (SPEC E.1, E.4): the statement as the
    replay starts it (``Argument``), named ``name``, with its referents, and ``kernel_term``.
    Elaborated as the session elaborates every command it sends
    (``core/ac/derived.elaborate_command``: ``~A`` and ``-A`` written out), so the kernel reads
    what Fellowship reads."""
    from core.ac.derived import elaborate_command
    from core.ac.prop_render import prop_to_command

    env = f"[{referents}] " if referents else ""
    verb = "antitheorem" if is_anti else "theorem"
    statement = elaborate_command(f"{verb} {name} : {env}({prop_to_command(conclusion)}).")
    return statement, kernel_term(prover, term)


def direct_certificate(prover, term: ProofTerm, name: str, conclusion: str, is_anti: bool,
                       referents: str = None) -> str:
    """The certificate the direct route checks: the document's logic and declarations as
    Fellowship's commands (``wrap/debate_session.declaration_command``), and the statement
    and term of ``kernel_statement`` (its author the caller)."""
    from core.ac.derived import elaborate_command
    from wrap.debate_session import declaration_command

    statement, text = kernel_statement(prover, term, f"typecheck_{name}", conclusion, is_anti, referents)
    doc = prover.doc
    lines = ["aida-certificate 1", f"id direct-{name}", f"logic {doc.logic} {'minimal' if doc.minimal else 'full'}"]
    for n, d in prover.declarations.items():
        command = declaration_command(n, d)            # a sort with brackets (G4 review 2.2)
        lines.append(command if getattr(d, "kind", "prop") == "sort" else elaborate_command(command))
    lines += ["statement " + statement, f"side {'refutation' if is_anti else 'proof'}", "term-origin caller",
              f"term {text}"]
    return "\n".join(lines) + "\n"


def term_sites(term) -> list:
    """The sites of a term in printing order: (kind, side, proposition or None)."""
    out, stack = [], [term]
    while stack:
        n = stack.pop()
        if isinstance(n, (Goal, Laog, Deleg, Geled)):
            out.append(("obligation" if isinstance(n, (Goal, Laog)) else "delegation",
                        "right" if isinstance(n, (Goal, Deleg)) else "left", n.prop))
            continue
        if isinstance(n, Sonc):
            kids = [n.context, n.term]
        elif isinstance(n, (Mu, Mutilde, Cons)):
            kids = [n.term, n.context]
        else:
            kids = [c for c in (getattr(n, "term", None), getattr(n, "context", None))
                    if isinstance(c, ProofTerm)]
        stack.extend(reversed(kids))
    return out


def site_difference(term, reported) -> str | None:
    """Where the sites the kernel reports (``site`` lines, in order) first differ from the
    term's own: kind, side and proposition, the proposition up to bound names and the spelling
    of ``~`` and ``-`` (``canonical_prop``, as the replay compares through the rebuilt term).
    A site of the term without a proposition is a difference until the author decides
    otherwise (G4 review 2.1, condition 2; plan item 28).  None when they agree."""
    mine = term_sites(term)
    if len(mine) != len(reported):
        return f"{len(mine)} site(s) in the term, {len(reported)} reported"
    for k, ((kind, side, prop), line) in enumerate(zip(mine, reported), 1):
        head, _, found = line.rpartition(" ; ")
        words = head.split(" : ")[0].split()
        if words[-2:] != [kind, side]:
            return f"site {k}: the term has a {kind} on the {side}, the kernel reports {' '.join(words[-2:])}"
        if prop is None:
            return f"site {k}: no proposition in the term"
        try:
            if canonical_prop(str(prop)) != canonical_prop(found):
                return f"site {k}: the term has {prop}, the kernel finds {found}"
        except Exception as e:
            return f"site {k}: the propositions cannot be compared ({type(e).__name__})"
    return None


def _typecheck_direct(prover, term, name, conclusion, is_anti, referents=None) -> ProofTerm:
    """The kernel checks the term, and its sites are compared with the term's; nothing is
    replayed and nothing rebuilt."""
    import aida_kernel

    try:
        certificate = direct_certificate(prover, term, name, conclusion, is_anti, referents)
    except Exception as e:     # Unprintable and the like: a refusal, as callers expect (G4 review 2.8)
        raise TypeCheckFailed(f"the kernel did not read the unfolded term for '{name}': "
                              f"no certificate could be written ({type(e).__name__}: {e})") from e
    try:
        verdict, sites = aida_kernel.check_direct(certificate)
    except ValueError as e:
        raise TypeCheckFailed(f"the kernel did not read the unfolded term for '{name}': {e}") from e
    # the background audit (wrap/audit/kernel.py, kernel/PLAN.md §7): the certificate with its verdict
    from wrap.audit.kernel import submit_certificate
    submit_certificate(certificate + f"verdict {verdict}\n" + "".join(f"site {s}\n" for s in sites),
                       "direct type check")
    if logger.isEnabledFor(logging.DEBUG):
        from pres.gen import pres_tree
        artifact(logger, "typecheck: the term sent", pres_tree(term))
        artifact(logger, "typecheck: what the kernel reports", "\n".join([verdict, *sites]))
    if verdict.startswith("refused"):
        raise TypeCheckFailed(f"the kernel refused the unfolded term for '{name}': {verdict}")
    difference = site_difference(term, sites)
    if difference is not None:
        raise TypeCheckFailed(f"the kernel's sites differ from the unfolded term's for '{name}': {difference}")
    logger.debug("typecheck: '%s' checked by the kernel: %s", name, verdict)
    return term


def _reason(error) -> str:
    """The code of a refusal: the kernel's from its verdict, Fellowship's from its message
    (``core/ac/fellowship_codes.py``), ``shape`` for a replay that rebuilt another term."""
    from core.ac.fellowship_codes import code_of

    text = str(error)
    if "the kernel refused" in text:
        return text.rsplit(": refused ", 1)[-1].split()[0]
    if "the kernel did not read" in text:
        return "not read"
    if "the kernel's sites differ" in text:
        return "sites"
    if "reconstructed a different term" in text:
        return "shape"
    cause = error.__cause__
    return code_of(str(cause)) if cause is not None else "Unknown"


def _typecheck_shadow(prover, term, name, conclusion, is_anti, referents=None) -> ProofTerm:
    from core.ac import kernel_tree

    try:
        rebuilt, replayed = _typecheck_replay(prover, term, name, conclusion, is_anti, referents), None
    except TypeCheckFailed as e:
        rebuilt, replayed = None, e
    try:
        _typecheck_direct(prover, term, name, conclusion, is_anti, referents)
        direct = None
    except TypeCheckFailed as e:
        direct = e
    except Exception as e:                        # the kernel's route failed: that is a difference
        direct = TypeCheckFailed(f"the kernel did not read the unfolded term for '{name}': "
                                 f"{type(e).__name__}: {e}")
    if replayed is None and direct is None:
        kernel_tree.count("typecheck", "both accept")
    elif replayed is not None and direct is not None:
        # two refusals agree: only acceptance is compared, and the pair of codes is counted
        # (the statistics file tabulates them).  The two check in different orders, so a wrong
        # term often stops each at a different fault (G4 review 2.5, 2.6; condition 6).
        kernel_tree.count("typecheck", f"both refuse: Fellowship {_reason(replayed)}, kernel {_reason(direct)}")
    elif replayed is not None and "not trivial" in str(replayed) \
            and _bound_names_only(prover, term, name, conclusion, is_anti, referents):
        # D-01 (decided by the author 2026-12-09): the kernel's propositions are the same up to
        # bound names, Fellowship's literally; filed so only when Fellowship accepts the term
        # with the renamings spelled out (P37 review, condition 3)
        kernel_tree.count("typecheck", "D-01: replay refuses as not trivial, kernel accepts")
    else:
        kernel_tree.count("typecheck", "replay refuses, kernel accepts" if replayed else
                          "replay accepts, kernel refuses")
        kernel_tree.record_mismatch("typecheck", name=name, conclusion=conclusion, anti=is_anti,
                                    replay=str(replayed) if replayed else "accepted",
                                    direct=str(direct) if direct else "accepted",
                                    certificate=_certificate_or_none(prover, term, name, conclusion,
                                                                     is_anti, referents))
    if replayed is not None:
        raise replayed
    return rebuilt


def _bound_names_only(*args) -> bool:
    """Whether Fellowship's refusal of a term the kernel accepted is D-01 alone (P37 review,
    condition 3): the kernel's certificate written for Fellowship
    (``aida_kernel.fellowship_certificate``: a leaf the same up to bound names spelled out by the
    quantifier and implication rules; a leaf that differs otherwise left as it is) is replayed in
    a Fellowship process of its own and accepted.  A wrong kernel's acceptance is left alone by
    the rewriting, so Fellowship refuses it and the comparison records the mismatch."""
    try:
        import aida_kernel
        sent = aida_kernel.fellowship_certificate(direct_certificate(*args) + "verdict accepted\n")
    except Exception:
        return False
    import sys
    import tempfile
    from pathlib import Path

    from wrap.audit.process import run
    with tempfile.TemporaryDirectory(prefix="acdc-d01-") as tmp:
        path = Path(tmp) / "sent.cert"
        path.write_text(sent)
        env = dict(os.environ, ACDC_BACKEND="fellowship", ACDC_TYPECHECK_ROUTE="replay", ACDC_PARSER="lark",
                   ACDC_AUDIT="off", ACDC_AUDIT_ISSUES="off")
        code, _ = run([sys.executable, "-m", "wrap.audit.fellowship_leg", str(path)],
                      cwd=str(Path(__file__).resolve().parents[2]), env=env, timeout=300)
    return code == 0


def _certificate_or_none(*args):
    try:
        return direct_certificate(*args)
    except Exception as e:
        return f"<no certificate: {type(e).__name__}: {e}>"


def _typecheck_replay(prover, term: ProofTerm, name: str, conclusion: str, is_anti: bool,
                      referents: str = None) -> ProofTerm:
    """Replay ``term`` through Fellowship as a theorem (antitheorem if
    ``is_anti``) for ``conclusion``, in the referent environment
    ``referents`` (``?x:Pub, ...``) if the debate is about a statement in
    one.  Returns the proof term Fellowship reconstructs; raises
    TypeCheckFailed otherwise."""
    import warnings
    # The replay is a check, not a step to narrate: silence the loggers that
    # would otherwise narrate it.  core.comp.enrich is here because its ~40
    # lines per replay drown the pipeline's own account at DEBUG, and the
    # enrichment below is part of the replay, not of the debate.
    quiet = [logging.getLogger("core.dc.argument"), logging.getLogger("fsp.wrapper"),
             logging.getLogger("core.comp.enrich")]
    levels = [lg.level for lg in quiet]
    for lg in quiet:
        lg.setLevel(logging.WARNING)
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")        # enrichment of scaffold wiring is not the point here
            body = PropEnrichmentVisitor(axiom_props=prover.declarations).visit(deepcopy(term))
            instructions = list(InstructionsGenerationVisitor().return_instructions(body))
    finally:
        for lg, level in zip(quiet, levels):
            lg.setLevel(level)
    logger.debug("typecheck: replaying '%s' (%s %s) as %d instruction(s)",
                 name, "antitheorem" if is_anti else "theorem", conclusion, len(instructions))
    if logger.isEnabledFor(TRACE):
        for i, instruction in enumerate(instructions, 1):
            logger.log(TRACE, "  typecheck: [%d] %s", i, instruction)
    check = Argument(prover, f"typecheck_{name}", conclusion, instructions, is_anti=is_anti,
                     referents=referents)
    # the steps encode a term: Fellowship's rules as the term applies them,
    # not the user's steps the derived connectives' tactics govern
    check.steps_from_term = True
    # the golden-corpus recorder, when on, keeps the term this replay checks
    # (wrap/backends/record.py; kernel/PLAN.md, 6.1)
    note_sent_term(prover, body, "typecheck")
    levels = [lg.level for lg in quiet]
    for lg in quiet:
        lg.setLevel(logging.WARNING)
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            check.execute()
    except ProverError as e:
        logger.debug("typecheck: Fellowship rejected '%s': %s", name, e)
        try:
            prover.send_command("discard theorem.")   # leave the prover clean
        except ProverError:
            pass
        raise TypeCheckFailed(
            f"Fellowship rejected the unfolded term for '{name}': {e}"
        ) from e
    finally:
        for lg, level in zip(quiet, levels):
            lg.setLevel(level)
    sent_shape, rebuilt_shape = shape(_peel_eta(term)), shape(_peel_eta(check.body))
    if sent_shape != rebuilt_shape:
        where = shape_mismatch(sent_shape, rebuilt_shape)
        if logger.isEnabledFor(logging.DEBUG):
            from pres.gen import pres_tree
            logger.debug("typecheck: '%s' was reconstructed differently", name)
            artifact(logger, "typecheck: the term sent", pres_tree(term))
            artifact(logger, "typecheck: what Fellowship rebuilt", pres_tree(check.body))
            if where is not None:
                path, mine, theirs = where
                artifact(logger, "typecheck: first difference at %s" % _path_text(path),
                         "sent:     %s\nrebuilt:  %s" % (mine, theirs))
        detail = ""
        if where is not None:
            detail = f" The shapes first differ at {_path_text(where[0])}."
        note_result(prover, "shape-mismatch", detail.strip())
        raise TypeCheckFailed(
            f"Fellowship reconstructed a different term for '{name}' than the one unfolded; "
            f"the instructions do not encode the term.{detail}"
        )
    logger.debug("typecheck: '%s' replayed through Fellowship, the two terms agree "
                 "up to alpha, site numbering and proposition spelling", name)
    if logger.isEnabledFor(logging.DEBUG):
        from pres.gen import pres_tree
        artifact(logger, "typecheck: the term sent", pres_tree(term))
        artifact(logger, "typecheck: what Fellowship rebuilt", pres_tree(check.body))
    return check.body


def typecheck_shared(prover, shared, name: str, checked=None) -> int:
    """Type-check a shared debate (core/dc/share.py) one definition at a
    time: replay each definition's skeleton - its body with every citation
    left as the open site of the cited statement - instead of the expanded
    term.  Returns the number of replays.

    Sound because names are transparent and typing is preserved by what
    expansion does at a citation: it puts there the cited definition's body
    (a term or context of the statement's type), a variable bound for that
    statement, or the statement's bare site.  So if every skeleton is
    well-typed, every expansion is.  The cost is the size of the document
    graph, not of the unfolded term.

    That holds whatever the spelling: the graph identifies ``~A`` with
    ``A -> false``, and so does Fellowship, which only ever sees the
    latter (tasks.org, aida-derived-negation).

    ``checked``, if a dict, maps the skeletons that already replayed in
    this document to the term Fellowship rebuilt for them, and is updated:
    declarations only grow, so a skeleton that type-checked once still
    does.  A skeleton found there is not replayed, but at DEBUG it is still
    reported with what Fellowship rebuilt then - the phase hands over its
    artifact either way.
    """
    replays = 0
    for debate, definition in shared.defs.items():
        if definition.trivial:
            continue                       # a bare site: nothing to check
        statement = definition.statement
        term = shared.skeleton(debate)
        key = (statement, shape(term))
        shown = f"{shared.graph.nodes.get(statement[0], statement[0])}[{statement[1][0]}]"
        if checked is not None and key in checked:
            if logger.isEnabledFor(logging.DEBUG):
                from pres.gen import pres_tree
                logger.debug("typecheck: the debate about %s was replayed earlier in this "
                             "document; not replayed again", shown)
                artifact(logger, "typecheck: the term sent", pres_tree(term))
                artifact(logger, "typecheck: what Fellowship rebuilt", pres_tree(checked[key]))
            continue
        try:
            rebuilt = typecheck(prover, term, f"{name}_{replays + 1}",
                                shared.graph.nodes.get(statement[0], statement[0]),
                                statement[1] == "context")
        except TypeCheckFailed as e:
            raise TypeCheckFailed(f"in the debate about {shown}, which '{name}' reaches: {e}") from e
        replays += 1
        if checked is not None:
            checked[key] = rebuilt
    logger.debug("typecheck: '%s' - %d definition(s) replayed, %d already checked or bare",
                 name, replays, len(shared.defs) - replays)
    return replays
