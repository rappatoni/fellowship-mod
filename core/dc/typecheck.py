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

``ACDC_TYPECHECK_ROUTE`` (kernel/PLAN.md 4.4, M5) chooses how: ``replay`` (the default,
the above), ``direct`` (the kernel checks the term itself, ``aida_kernel.check_direct``:
no instructions, no second term to compare), or ``shadow`` (both; the replay's answer is
returned, and a difference - one accepting, or two refusals for different reasons where
Fellowship's reason has a code - is recorded as in ``core/ac/kernel_tree.py``).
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
    route = os.environ.get("ACDC_TYPECHECK_ROUTE", "replay")
    if route == "replay":
        return _typecheck_replay(prover, term, name, conclusion, is_anti, referents)
    if route == "direct":
        return _typecheck_direct(prover, term, name, conclusion, is_anti, referents)
    if route == "shadow":
        return _typecheck_shadow(prover, term, name, conclusion, is_anti, referents)
    raise ValueError(f"ACDC_TYPECHECK_ROUTE must be replay, direct or shadow, not {route!r}")


def direct_certificate(prover, term: ProofTerm, name: str, conclusion: str, is_anti: bool,
                       referents: str = None) -> str:
    """The certificate the direct route checks: the document's logic and declarations as
    Fellowship's commands (``wrap/debate_session.declaration_command``), the statement as the
    replay starts it (``Argument``), and the term the replay would encode - enriched as for
    the replay, printed and written in the kernel's syntax as the recorder's sent terms are
    (``core/ac/kernel_syntax.py``), its author the caller.  The commands are elaborated as
    the session elaborates every command it sends (``core/ac/derived.elaborate_command``:
    ``~A`` and ``-A`` written out), so the kernel reads what Fellowship reads."""
    import warnings
    from core.ac.derived import elaborate_command
    from core.ac.kernel_syntax import formulas_of, kernel_text
    from core.ac.prop_render import prop_to_command
    from pres.gen import ProofTermGenerationVisitor
    from wrap.debate_session import declaration_command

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
    text = kernel_text(body, formulas_of(verbose))
    doc = prover.doc
    env = f"[{referents}] " if referents else ""
    verb = "antitheorem" if is_anti else "theorem"
    lines = ["aida-certificate 1", f"id direct-{name}", f"logic {doc.logic} {'minimal' if doc.minimal else 'full'}"]
    lines += [elaborate_command(declaration_command(n, d)) for n, d in prover.declarations.items()]
    lines += ["statement " + elaborate_command(f"{verb} typecheck_{name} : {env}({prop_to_command(conclusion)})."),
              f"side {'refutation' if is_anti else 'proof'}", "term-origin caller", f"term {text}"]
    return "\n".join(lines) + "\n"


def _typecheck_direct(prover, term, name, conclusion, is_anti, referents=None) -> ProofTerm:
    """The kernel checks the term; nothing is replayed and nothing rebuilt."""
    import aida_kernel

    certificate = direct_certificate(prover, term, name, conclusion, is_anti, referents)
    try:
        verdict, sites = aida_kernel.check_direct(certificate)
    except ValueError as e:
        raise TypeCheckFailed(f"the kernel did not read the unfolded term for '{name}': {e}") from e
    if logger.isEnabledFor(logging.DEBUG):
        from pres.gen import pres_tree
        artifact(logger, "typecheck: the term sent", pres_tree(term))
        artifact(logger, "typecheck: what the kernel reports", "\n".join([verdict, *sites]))
    if verdict.startswith("refused"):
        raise TypeCheckFailed(f"the kernel refused the unfolded term for '{name}': {verdict}")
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
        mine, theirs = _reason(direct), _reason(replayed)
        kernel_tree.count("typecheck", f"both refuse: Fellowship {theirs}, kernel {mine}")
        if theirs not in ("Unknown", "shape") and theirs != mine:
            kernel_tree.record_mismatch("typecheck", name=name, conclusion=conclusion, anti=is_anti,
                                        replay=str(replayed), direct=str(direct),
                                        certificate=_certificate_or_none(prover, term, name, conclusion,
                                                                         is_anti, referents))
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
