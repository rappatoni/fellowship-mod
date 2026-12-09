"""The document's environment in the kernel (kernel/PLAN.md M6, M9; kernel/SPEC.org E.4), and
the session's three switches (``SWITCHES``, ``setting``).

The session's backend (``ProverWrapper.backend_mode``; ``ACDC_BACKEND``, ``--backend``) says who
executes its commands and keeps the document's environment - its sorts, axioms, denials,
theorems and logic:

- ``kernel`` (the default since the cut-over, M9): the kernel's proof-state engine executes the
  commands (``wrap/backends/kernel.py``), no Fellowship process is started, and the document's
  environment is the engine's (``Document.env``); the document's declarations are derived from
  it (``derive``), and a theorem enters only when the kernel accepts its term.
- ``fellowship``: the old route whole - Fellowship executes the commands and its ``decls``
  payload gives the declarations; no kernel is used for them (with Lark and the replayed type
  check unless set otherwise: ``FELLOWSHIP_ROUTE``).
- ``shadow``: both. Fellowship's answers are used, and after every command that changes the
  environment (``declare``, ``deny``, ``qed``) the two environments are compared, all
  declarations with their kinds and printed sorts or propositions. A difference is recorded as
  in ``core/ac/kernel_tree.py`` (and fails the test that caused it); the document is then not
  compared again, since every later comparison would repeat it.

Under ``shadow`` the kernel's environment follows the commands the session sends, after
Fellowship has answered them (``ProverWrapper._send``): an environment command is applied as
sent (elaborated); a theorem closed with ``qed`` is checked by the kernel on Fellowship's final
term (``Env.add_theorem``, origin ``fellowship``).
AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import logging
import os
import re

logger = logging.getLogger(__name__)

BACKENDS = ("fellowship", "kernel", "shadow")
PARSERS = ("lark", "kernel", "shadow")
TYPECHECK_ROUTES = ("replay", "direct", "shadow")

#: A session's three switches (kernel/PLAN.md 4.4, plan item 34 d): the session's own value, else
#: the environment variable, else the default, the kernel's since the cut-over (M9).  The old
#: route whole is ``fellowship``, ``lark``, ``replay`` (``acdc --backend fellowship``).
SWITCHES = {"backend": ("ACDC_BACKEND", BACKENDS, "kernel"),
            "parser": ("ACDC_PARSER", PARSERS, "kernel"),
            "typecheck_route": ("ACDC_TYPECHECK_ROUTE", TYPECHECK_ROUTES, "direct")}

#: The parser's and the type check's defaults on the Fellowship route, whole: under the
#: ``fellowship`` backend, and under ``shadow``, whose answers are Fellowship's.
FELLOWSHIP_ROUTE = {"parser": "lark", "typecheck_route": "replay"}


def setting(name: str, value=None, *, backend: str = None) -> str:
    """The switch ``name`` (``backend``, ``parser``, ``typecheck_route``): ``value`` when given,
    else its environment variable, else its default, which for the parser and the type check is
    the Fellowship route's when ``backend`` is ``fellowship`` or ``shadow``; ValueError for a
    value not allowed."""
    variable, allowed, default = SWITCHES[name]
    if backend in ("fellowship", "shadow"):
        default = FELLOWSHIP_ROUTE.get(name, default)
    found = value if value is not None else os.getenv(variable, default)
    if found not in allowed:
        raise ValueError(f"{variable} must be one of {', '.join(allowed)}, not {found!r}")
    return found
_ENV_COMMAND = re.compile(r"^\s*(declare|deny)\s")
_OPEN = re.compile(r"^\s*(theorem|antitheorem)\s+([^\s:\[]+)")


def backend(prover=None) -> str:
    """Who executes ``prover``'s commands: the session's setting (``ProverWrapper.backend_mode``),
    or for no session the process's default."""
    mode = getattr(prover, "backend_mode", None)
    return mode if mode is not None else setting("backend")


def kernel_of(prover):
    """The session's kernel (SPEC E.4: one per session, owning its store)."""
    k = getattr(prover, "_kernel", None)
    if k is None:
        import aida_kernel
        k = prover._kernel = aida_kernel.Kernel()
    return k


def engine(prover):
    """The kernel backend's engine session, when the kernel executes the commands."""
    return getattr(getattr(prover, "backend", None), "session", None)


def fresh_env(prover) -> None:
    """A new document, or its logic set at its head: the empty environment in its logic (under
    the kernel backend: the engine's)."""
    doc = prover.doc
    doc.env, doc.env_open, doc.env_diverged, doc.env_seen = None, None, False, 0
    if engine(prover) is not None:
        doc.env = engine(prover).env()
    elif backend(prover) != "fellowship":
        doc.env = kernel_of(prover).env(doc.logic, doc.minimal)


def before(prover, command: str):
    """What the reply to ``command`` will be compared with: before ``qed``, the open theorem's
    statement and Fellowship's term as it stands."""
    doc = prover.doc
    if getattr(doc, "env", None) is None or command.strip().rstrip(".").strip() != "qed":
        return None
    state = prover.last_state if isinstance(prover.last_state, dict) else {}
    return doc.env_open, state.get("proof-term")


def after(prover, command: str, state, pending, error=None) -> None:
    """``command`` (as sent) has been answered: ``state``, or ``error`` when Fellowship refused
    it with an error (``ProverError``)."""
    doc = prover.doc
    if getattr(doc, "env", None) is None:
        return
    word = command.strip().rstrip(".").strip()
    if engine(prover) is not None:
        # the kernel executed the command: its environment is the document's
        if word == "qed" or _ENV_COMMAND.match(command) or word == "discard all":
            doc.env = engine(prover).env()
            derive(prover)
        return
    opened = _OPEN.match(command)
    if opened:
        mode = (state or {}).get("mode")
        doc.env_open = command.strip() if error is None and mode not in (None, "idle") else None
        return
    if word == "discard theorem":
        doc.env_open = None
        return
    if word == "qed":
        statement, term_text = pending or (None, None)
        doc.env_open = None
        if statement and term_text and error is None:
            _theorem(prover, statement, term_text)
        _compare_or_derive(prover, command, state if error is None else prover.last_state)
        return
    if _ENV_COMMAND.match(command):
        if error is not None or (state or {}).get("mode") not in (None, "idle"):
            return                     # inside a proof: Fellowship refuses it (Instr_misuse)
        import aida_kernel
        try:
            doc.env = doc.env.command(command)
        except aida_kernel.KernelError as e:
            logger.debug("kernel environment: %s refused (%s)", command.strip(), e.args)
        _compare_or_derive(prover, command, state)


def _theorem(prover, statement: str, term_text: str) -> None:
    """Fellowship accepted ``qed``: the kernel checks the term and enters the theorem."""
    import aida_kernel
    from core.ac.grammar import Grammar, ProofTermTransformer
    from core.ac.resolve import resolve
    from core.dc.argument import Argument
    from core.dc.typecheck import kernel_term

    doc = prover.doc
    try:
        text = Argument._normalize_pt_to_unicode(Argument._unquote(term_text))
        body = resolve(ProofTermTransformer().transform(Grammar().parser.parse(text)), prover.declarations)
        kernel_text = kernel_term(prover, body)
    except Exception as e:                        # the wrapper cannot write the term
        logger.warning("kernel environment: the term of '%s' could not be written for the kernel: %s",
                       statement, e)
        return
    try:
        doc.env = doc.env.add_theorem(statement, kernel_text, "fellowship")
    except aida_kernel.KernelError as e:
        logger.warning("kernel environment: '%s' refused by the kernel: %s", statement, e.args)


def fellowship_declarations(prover, state) -> set | None:
    """Fellowship's ``decls`` payload as (name, kind, sort or proposition)."""
    decls = (state or {}).get("decls") if isinstance(state, dict) else None
    if not isinstance(decls, list):
        return None
    out = set()
    for entry in decls:
        name, kind = entry.get("name"), entry.get("kind")
        if not name or kind not in ("sort", "prop", "moxia"):
            continue
        text = entry.get("sort") if kind == "sort" else entry.get("prop")
        out.add((prover._unquote(name), kind, prover._unquote(text) if isinstance(text, str) else text))
    return out


def _canonical_declarations(declarations) -> set:
    """Declarations with their propositions up to bound names and the merging of quantifiers
    (kernel DIVERGENCES D-01, D-02: the kernel prints forall x:N, forall y:N as forall x,y:N)."""
    from core.dc.debate_graph import canonical_prop
    out = set()
    for name, kind, text in declarations:
        if kind in ("prop", "moxia"):
            try:
                text = canonical_prop(text)
            except Exception:
                pass
        out.add((name, kind, text))
    return out


def _compare_or_derive(prover, command: str, state) -> None:
    doc = prover.doc
    if backend(prover) == "kernel":
        derive(prover)
        return
    if backend(prover) != "shadow" or doc.env_diverged:
        return
    from core.ac import kernel_tree
    theirs = fellowship_declarations(prover, state)
    if theirs is None:
        return
    mine = _canonical_declarations(doc.env.declarations())
    theirs = _canonical_declarations(theirs)
    kernel_tree.count("environment", "same" if mine == theirs else "differ")
    if mine != theirs:
        doc.env_diverged = True
        kernel_tree.record_mismatch("environment", command=command.strip(), logic=doc.logic_name,
                                    fellowship=sorted(map(list, theirs - mine)),
                                    kernel=sorted(map(list, mine - theirs)))


def derive(prover, order=None) -> None:
    """``kernel``: the document's declarations from the environment, in the order the
    payload's merge gives them (``ProverWrapper._update_declarations_from_state``): a name
    declared again keeps its first entry, and the names a command adds - one kind each
    command - come in the order Fellowship's payload lists them, by name (its signature is a
    map ordered by the names' bytes, which Python's order of strings follows).  ``order``: the
    names of a derived environment (a debate's session, plan item 34 b) in the order their
    commands would have been sent, one name each: the parent's."""
    from core.ac.signature import Declaration
    doc = prover.doc
    seen = getattr(doc, "env_seen", 0)
    added = doc.env.declarations(seen)
    doc.env_seen = seen + len(added)
    new = sorted((name, kind, text) for name, kind, text in added if name not in doc.declarations)
    if order is not None:
        rank = {name: i for i, name in enumerate(order)}
        new.sort(key=lambda entry: rank.get(entry[0], len(rank)))     # stable: the rest by name
    for name, kind, text in new:
        if name in doc.declarations:          # a name with two kinds keeps its first
            continue
        shown = prover._as_written(name, text) if kind == "prop" else text
        doc.declarations[name] = Declaration(shown, kind)
        prover.bump_revision()
