"""The service layer: what a session can do, as calls that return results
(tasks.org, aida-service-layer; Phase 3 of aida-dui-api).

``Service(session)`` wraps one session (``wrap.prover.ProverWrapper``).
Every operation

- holds the session's lock, so a compound operation (a replay, a type
  check, an evaluation) is never interleaved with another call;
- collects the warnings and errors the code it runs logs, in its own
  thread, into ``diagnostics`` - on the result, or on the error it raises;
- returns a result object (a dataclass carrying the domain objects: the
  graph, the terms, the labelling), or raises an ``AidaError`` with a
  stable ``code``.

Nothing here prints.  The CLI (wrap/cli.py) is a printer over these calls
and keeps its own output; JSON is the next phase.  Out of the service, and
CLI-only: the deprecated term-level commands (reduce, normalize,
render-nf, the projections, expand) and ``explain``.  Proofs
are recorded as whole blocks; stepping through one with goal feedback is
not offered (tasks.org, aida-live-proving).
"""

from __future__ import annotations

import copy
import functools
import logging
import re
import threading
from dataclasses import dataclass, field
from typing import Any, Dict, List, Optional, Tuple

from core.ac.ast import FirstOrderNotSupported
from core.comp.oracle import AdfBddNotFound, AdfBddTimeout
from core.dc.debate_graph import DebateCompileError, DebateGraph, canonical_prop, declaration_kinds
from core.logging_util import artifact
from wrap.prover import ProverError

logger = logging.getLogger("fsp.wrapper")
_pipeline_logger = logging.getLogger("core.dc.issue")


# ---------------------------------------------------------------------------
# Errors
# ---------------------------------------------------------------------------

class AidaError(Exception):
    """A refusal or failure of a service call.  ``code`` is stable;
    ``stage`` names the step that refused (graph, evaluate, label, ...);
    ``diagnostics`` holds what was logged during the call."""

    code = "error"

    def __init__(self, message: str, *, stage: Optional[str] = None, cause: Optional[BaseException] = None):
        super().__init__(message)
        self.stage = stage
        self.cause = cause
        self.diagnostics: List["Diagnostic"] = []


class NotFound(AidaError):
    code = "not_found"


class InvalidRequest(AidaError):
    """The request itself is malformed: an unknown option, an issue that
    does not parse, a target of the wrong kind."""
    code = "invalid"


class Refused(AidaError):
    """The pipeline refused the request: the cause says why."""
    code = "refused"


class LogicRefused(Refused):
    code = "logic"


class UnfoldRefused(Refused):
    code = "unfold"


class TypeCheckRefused(Refused):
    code = "typecheck"


class CompileRefused(Refused):
    code = "compile"


class EvaluationFailed(Refused):
    code = "evaluation"


class TooDeep(Refused):
    """A term walk exceeded the recursion limit (aida-deep-term-recursion)."""
    code = "recursion"


class LabellerMissing(AidaError):
    """adf-bdd is not installed: there is no labelling."""
    code = "adf_bdd_missing"


class LabellerTimeout(AidaError):
    """adf-bdd did not finish within ADF_BDD_TIMEOUT (aida-labeller-timeout-error)."""
    code = "adf_bdd_timeout"


class ContentRefused(Refused):
    """The document refused a declaration, argument, statement or debate
    move: a name clash, a failed replay, a strictness demand."""
    code = "content"


# ---------------------------------------------------------------------------
# Diagnostics
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class Diagnostic:
    level: str          # "warning" | "error" | "critical"
    logger: str
    message: str


_CAPTURED_LOGGERS = ("core", "pres", "wrap", "fsp")
_depth = threading.local()


class _Collector(logging.Handler):
    """Collects WARNING+ records logged in one thread."""

    def __init__(self, thread: int):
        super().__init__(level=logging.WARNING)
        self.thread = thread
        self.items: List[Diagnostic] = []

    def emit(self, record: logging.LogRecord) -> None:
        if record.thread == self.thread:
            self.items.append(Diagnostic(record.levelname.lower(), record.name, record.getMessage()))


def _unsupported_syntax(name: str, error) -> str:
    """One line for an argument whose proposition or proof term AIDA cannot
    read: the connective, when it is one AIDA does not have."""
    text = str(error)
    for symbol, word in (("/\\", "conjunction"), ("\\/", "disjunction")):
        if symbol in text:
            return (f"'{name}' uses a {word} ({symbol}): it can be declared, but AIDA "
                    f"cannot argue about it yet; the argument is not registered.")
    return f"'{name}' cannot be read by AIDA ({text.splitlines()[0]}); the argument is not registered."


def _command_conclusion(prop: str) -> str:
    """A proposition as a graph prints it (``Bird Tweety``) in Fellowship's
    command syntax (``Bird[Tweety]``), which a replayed conclusion needs;
    as written if AIDA cannot parse it."""
    from core.ac.prop_render import prop_to_command
    try:
        return prop_to_command(prop)
    except Exception:
        return prop


def _same_statement(a: str, b: str) -> bool:
    try:
        return canonical_prop(a) == canonical_prop(b)
    except Exception:
        return a.replace(" ", "") == b.replace(" ", "")


def _binder_names(body) -> set:
    """The names a term binds (mu, mu', lambda, lambda-bar)."""
    from core.ac.ast import Mu, Mutilde, Lamda, Admal, ProofTerm
    found = set()

    def walk(node):
        if isinstance(node, Mu):
            found.add(node.id.name)
        elif isinstance(node, Mutilde):
            found.add(node.di.name)
        elif isinstance(node, Lamda):
            found.add(node.di.di.name)
        elif isinstance(node, Admal):
            found.add(node.id.id.name)
        for slot in ("term", "context"):
            child = getattr(node, slot, None)
            if isinstance(child, ProofTerm):
                walk(child)

    if body is not None:
        walk(body)
    return found


def _operation(method):
    """Run a service method under the session lock, collecting its
    diagnostics onto the result (a dataclass with ``diagnostics``) or onto
    the AidaError it raises.  Nested operations share the outer collector,
    and each also gets what was logged during its own call - so an entry
    of a document check carries its own warnings (tasks.org,
    aida-check-dropped-argument)."""

    @functools.wraps(method)
    def wrapper(self, *args, **kwargs):
        with self.session.lock:
            outer = getattr(_depth, "collector", None)
            if outer is not None:
                start = len(outer.items)
                try:
                    result = method(self, *args, **kwargs)
                except AidaError as e:
                    e.diagnostics = list(outer.items[start:])
                    raise
                if hasattr(result, "diagnostics"):
                    result.diagnostics = list(outer.items[start:])
                return result
            collector = _Collector(threading.get_ident())
            loggers = [logging.getLogger(name) for name in _CAPTURED_LOGGERS]
            for lg in loggers:
                lg.addHandler(collector)
            _depth.collector = collector
            try:
                result = method(self, *args, **kwargs)
            except AidaError as e:
                e.diagnostics = list(collector.items)
                raise
            finally:
                _depth.collector = None
                for lg in loggers:
                    lg.removeHandler(collector)
            if hasattr(result, "diagnostics"):
                result.diagnostics = list(collector.items)
            return result

    return wrapper


# ---------------------------------------------------------------------------
# Targets
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class Target:
    """What a query is about: a registered argument, a recorded debate, an
    issue (a statement: canonical key and side), or the document itself.
    ``text`` is how the user wrote it, used in messages."""

    kind: str                       # "argument" | "debate" | "issue" | "document"
    text: str
    issue: Optional[Tuple[str, str]] = None

    @property
    def name(self) -> str:
        return self.text


def _parse_issue_text(text: str) -> Tuple[str, str]:
    spec = text[len("issue "):].strip()
    if spec.startswith(":") and not spec.endswith(":"):
        prop, side = spec[1:].strip(), "term"
    elif spec.endswith(":") and not spec.startswith(":"):
        prop, side = spec[:-1].strip(), "context"
    else:
        raise InvalidRequest(f"An issue is written ':X' (X proved) or 'X:' (X refuted), not '{spec}'.")
    try:
        return (canonical_prop(prop), side)
    except Exception as e:
        raise InvalidRequest(f"Cannot read the proposition '{prop}': {e}", cause=e)


# ---------------------------------------------------------------------------
# Results
# ---------------------------------------------------------------------------

@dataclass
class IssueTerm:
    """The debate about a target: its issue, the unfolded term (if asked
    for, or needed for the type check) and the shared form (None on the
    unfolded route's term, for a debate, and for an argument the document
    refused - ``own_term`` then marks that the term is the argument's own)."""
    target: Target
    argument: Any
    debate: Any
    issue: Optional[Tuple[str, str]]
    term: Any
    shared: Any
    own_term: bool = False
    diagnostics: List[Diagnostic] = field(default_factory=list)


@dataclass
class GraphResult:
    target: Target
    argument: Any
    debate: Any
    graph: DebateGraph
    term: Any = None
    whole: bool = False                       # a debate's whole scope
    labels: Optional[Dict] = None             # the labelling drawn over the graph
    labels_unavailable: Optional[str] = None  # why there is none
    labelling: Optional[str] = None           # which labelling ``labels`` is
    #: {argument name: number}: the arguments the user wrote, numbered in the
    #: document's order, or for a debate in the order of first utterance
    order: Dict[str, int] = field(default_factory=dict)
    order_source: str = "document"            # "document" or "debate"
    #: the node of the issue a focused graph (an argument's, an issue's or a
    #: debate's) is about, drawn on top; None for the document graph
    root: Optional[str] = None
    diagnostics: List[Diagnostic] = field(default_factory=list)


@dataclass
class LabelResult:
    target: Target
    graph: DebateGraph
    semantics: str
    labellings: List[Dict]
    diagnostics: List[Diagnostic] = field(default_factory=list)


@dataclass
class Evaluation:
    target: Target
    mode: str
    semantics: str
    base: str
    witness: Any
    favour: bool
    normal_form: Any
    nf_class: str
    sigma: Dict
    graph: DebateGraph
    diagnostics: List[Diagnostic] = field(default_factory=list)
    #: the debate an argument was evaluated in (recorded at the time), or None
    context: Optional[str] = None


@dataclass
class WitnessEvaluations:
    """``evaluate ... credulous all``: one evaluation per accepting witness
    labelling, numbered as `label` numbers them."""
    target: Target
    semantics: str
    base: str
    results: List[Tuple[int, Any, str, Dict]]     # (number, normal form, class, sigma)
    diagnostics: List[Diagnostic] = field(default_factory=list)
    context: Optional[str] = None


@dataclass
class TermResult:
    target: Target
    which: str
    description: str
    term: Any                                 # a ProofTerm, or text for "registered"
    revision: int
    diagnostics: List[Diagnostic] = field(default_factory=list)


@dataclass
class Rendering:
    target: Target
    which: Optional[str]
    style: Optional[str]
    description: str
    text: str
    diagnostics: List[Diagnostic] = field(default_factory=list)


@dataclass
class Shared:
    target: Target
    issue: Tuple[str, str]
    display: str                              # the issue as `Prop[t]`
    text: str
    named: Dict
    diagnostics: List[Diagnostic] = field(default_factory=list)


@dataclass
class Tree:
    target: Target
    dot: str
    labelled: bool
    graph_refused: Optional["AidaError"] = None   # the graph refusal, if any
    labels_unavailable: Optional[str] = None      # adf-bdd missing
    diagnostics: List[Diagnostic] = field(default_factory=list)


@dataclass
class ArgumentInfo:
    name: str
    conclusion: str
    anti: bool
    kind: str                                 # "argument" | "statement"
    strict: bool
    in_document: bool


@dataclass
class DebateInfo:
    name: str
    issue: str
    onus: str
    scope: str
    moves: List[str]
    finished: bool
    #: "recipe" (debate ... cedat tempus), "registered" (by its term, or
    #: imported), "extension" (debate NAME extends PARENT)
    kind: str = "recipe"
    parent: Optional[str] = None
    #: a registered debate's arguments in its session, and those refused
    arguments: List[str] = field(default_factory=list)
    refused: Dict[str, str] = field(default_factory=dict)
    #: its round trip (core/dc/roundtrip.py), and where it was imported from
    roundtrip: Optional[Dict[str, Any]] = None
    source: Optional[Dict[str, Any]] = None


def debate_info(d) -> DebateInfo:
    """What a debate is, for the inventory and a debate result."""
    from core.dc.debate import RegisteredDebate
    info = DebateInfo(d.name, d.issue_prop, d.onus, d.scope, [str(m) for m in d.moves], d.finished)
    if not isinstance(d, RegisteredDebate):
        return info
    info.kind = "extension" if d.extension else "registered"
    info.parent = d.parent
    session = d.debate_session.session if d.debate_session.alive else None
    info.arguments = (sorted(n for n in session.arguments) if session is not None
                      else [a.name for a in d.debate_session.spec.arguments])
    info.refused = dict(d.refused)
    if d.roundtrip is not None:
        r = d.roundtrip
        info.roundtrip = {"literal": r.literal, "path": r.path, "given": r.given,
                          "recompiled": r.recompiled, "graphs_equal": r.graphs_equal,
                          "labels_equal": r.labels_equal}
    if d.provenance is not None:
        info.source = {"language": d.provenance["language"], "source": d.provenance["source"]}
    return info


@dataclass
class Inventory:
    logic: str
    revision: int
    declarations: Dict[str, Tuple[str, str]]  # name -> (kind, text)
    arguments: List[ArgumentInfo]
    debates: List[DebateInfo]
    names: Dict[str, str]
    diagnostics: List[Diagnostic] = field(default_factory=list)


@dataclass
class Done:
    """A content operation that succeeded; ``value`` is what it made (an
    Argument, a Debate, a Move, a Document), ``message`` says so."""
    message: str
    value: Any = None
    diagnostics: List[Diagnostic] = field(default_factory=list)


@dataclass
class Report:
    """A document check: one entry per unit of the text, in order - the
    interpreter's Outcome (wrap/interpreter.py) with its span, status,
    message, error and result.  ``ok`` holds when nothing was refused or
    failed; a query the pipeline refused (``reported``) does not count."""
    entries: List[Any]
    ok: bool
    seconds: float
    diagnostics: List[Diagnostic] = field(default_factory=list)


@dataclass
class ImportReport:
    """A document imported from another formalism (wrap/importers.py): the
    text the importer wrote, its provenance (None if the importer gives
    none) and the check of that text."""
    language: str
    text: str
    sources: Optional[Dict]
    report: Report
    diagnostics: List[Diagnostic] = field(default_factory=list)


@dataclass
class HammerReport:
    """What a hammer constructed (wrap/hammers.py) and what of it the
    document took: the arguments and debates registered, the notes of the
    hammer and of every refused registration or move, and the fragment."""
    issue: str
    reasoner: str
    arguments: List[str]
    debates: List[str]
    notes: List[str]
    text: str
    diagnostics: List[Diagnostic] = field(default_factory=list)

    @property
    def message(self) -> str:
        head = (f"hammer {self.reasoner}: {len(self.arguments)} argument(s) and "
                f"{len(self.debates)} debate(s) registered about {self.issue}")
        return "\n".join([head] + [f"  note: {n}" for n in self.notes])


#: Which of an argument's terms `term`/`render`/`tree` can show
#: (aida-unfold-entrypoints).
TERM_SELECTORS = ("registered", "enriched", "unfolded", "normal", "evaluated")
RENDER_STYLES = ("argumentation", "dialectical", "intuitionistic", "vanilla", "pruefschema",
                 "checklist", "mirror")
MODES = ("skeptical", "credulous")
SEMANTICS = ("grounded", "complete", "preferred", "stable")
BASES = ("cbn", "cbv")


def render_term(term, style: str, declarations=None, decorations=None) -> str:
    """A term in one of the natural-language styles (pres/nl.py), or in the
    mirror syntax (pres/mirror.py: contexts read right to left)."""
    if style.strip().lower() == "mirror":
        from pres.mirror import MirrorNotSupported, render
        try:
            return render(term)
        except MirrorNotSupported as e:
            raise InvalidRequest(f"render mirror: {e}; the mirror syntax covers the "
                                 f"propositional constructors only, without negation.")
    from pres.nl import pretty_natural
    sem = render_semantics(style)
    return pretty_natural(term, sem, declarations=declarations or {}, decorations=decorations or {})


def render_semantics(style: str):
    """The rendering semantics of a natural-language style (pres/nl.py)."""
    from pres.nl import (natural_language_argumentative_rendering, dialectical_rendering,
                         natural_language_rendering, pruefschema_rendering, checklist_rendering,
                         vanilla_rendering)
    sem = {"argumentation": natural_language_argumentative_rendering,
           "dialectical": dialectical_rendering,
           "intuitionistic": natural_language_rendering,
           "vanilla": vanilla_rendering,
           "pruefschema": pruefschema_rendering,
           "checklist": checklist_rendering}.get(style.strip().lower())
    if sem is None:
        raise InvalidRequest(f"Invalid render style '{style}' (expected: {', '.join(RENDER_STYLES)})")
    return sem


# ---------------------------------------------------------------------------
# The service
# ---------------------------------------------------------------------------

from pres.decorations import render_prop  # noqa: E402



def site_marker(marker: str):
    """(kind, statement, refuted) of a shared debate's site marker:
    ``?:A`` / ``!:A`` on the term side, ``A:?`` / ``A:!`` on the context
    side (``Shared.marker``); ``!`` presumed, ``?`` owed.  A statement may
    hold colons itself (``forall x:S, ...``), so only the ends are read
    (review finding 1, tasks.org aida-referents-review-findings)."""
    if marker[:2] in ("?:", "!:"):
        return marker[0], marker[2:].strip(), False
    if marker[-2:] in (":?", ":!"):
        return marker[-1], marker[:-2].strip(), True
    raise ValueError(f"not a site marker: {marker!r}")


class Service:
    def __init__(self, session):
        self.session = session

    @classmethod
    def of(cls, session) -> "Service":
        """The service of a session (one per session, kept on it)."""
        service = getattr(session, "_service", None)
        if service is None:
            service = cls(session)
            session._service = service
        return service

    # -- targets -----------------------------------------------------------

    def target(self, text: str) -> Target:
        """Read a target as the CLI writes it: ``document``, ``issue :X`` /
        ``issue X:``, a debate's name, or an argument's name."""
        text = text.strip()
        if text == "document":
            return Target("document", text)
        if text.startswith("issue "):
            return Target("issue", text, _parse_issue_text(text))
        if text in self.session.debates:
            return Target("debate", text)
        return Target("argument", text)

    def _as_target(self, target) -> Target:
        return target if isinstance(target, Target) else self.target(target)

    def _logic_refusal(self) -> Optional[str]:
        """Why the document's logic admits no debates, or None.  Debates are
        classical: their scaffolds throw to a second conclusion, which LJ
        forbids.  Minimal logic changes the negation proof terms (no ex
        falso, no `_F_`), on which the compiler and the unfolder are
        untested."""
        if self.session.logic == "lj":
            return ("debates are classical (their scaffolds throw to a second conclusion, "
                    "which LJ forbids); start the document with `new document.` (lk).")
        if self.session.minimal:
            return ("debates are not supported in minimal logic yet (its negation proof "
                    "terms are untested in the compiler); start the document with `new document.`")
        return None

    # -- documents and settings ----------------------------------------------

    @_operation
    def new_document(self, logic: str = "lk", minimal: bool = False) -> Done:
        try:
            doc = self.session.new_document(logic, minimal)
        except (ValueError, ProverError) as e:
            raise ContentRefused(str(e), stage="new document", cause=e)
        return Done(f"New document ({doc.logic_name}).", doc)

    @_operation
    def load(self, path: str) -> Done:
        """Replace the document with the file's (``load FILE``)."""
        from wrap.cli import execute_script
        execute_script(self.session, path, strict=False, stop_on_error=False, isolate=False,
                       new_document=True)
        return Done(f"Loaded {path}.", self.session.doc)

    @_operation
    def check(self, text: str) -> Report:
        """Check a whole document: replay ``text`` in a new document of this
        session and report on every command (tasks.org,
        aida-document-check).  The check goes on after a refusal or an
        error, so one pass shows every problem; it stops at ``%stop`` and at
        a broken prover connection.  Commands only the CLI runs (explain,
        the deprecated term-level commands, load) are skipped."""
        import time
        from wrap.interpreter import Interpreter
        from wrap.syntax import parse_units
        started = time.monotonic()
        self.session.new_document()
        interpreter = Interpreter(self.session)
        entries = []
        for item in parse_units(text):
            o = interpreter.execute(item)
            if o.status == "cli":
                o.status, o.message = "skipped", "a command only the CLI runs"
            entries.append(o)
            if o.status in ("stop", "fatal"):
                break
        if interpreter.recording is not None:
            logger.warning("'%s' was not closed with `dixi.`; it is not registered.",
                           interpreter.recording["name"])
        ok = all(o.status not in ("refused", "error", "fatal") for o in entries)
        return Report(entries, ok, time.monotonic() - started)

    @_operation
    def import_document(self, language: str, data: Any, *, name: str = "imported") -> ImportReport:
        """Translate ``data`` (the importer's input, e.g. s(CASP) JSON) with
        the importer for ``language`` and check the resulting document in
        a new document of this session.  The provenance, where the importer
        gives it, maps the document's blocks and binders back to ``data``."""
        from wrap.importers import (ImporterNotFound, SourceImportError, load_importer,
                                    missing_importer_message)
        try:
            translate = load_importer(language)
        except ImporterNotFound:
            raise NotFound(missing_importer_message(language), stage="import")
        try:
            result = translate(data)
        except SourceImportError as e:
            raise ContentRefused(str(e), stage="import", cause=e)
        if hasattr(result, "to_fspy_with_sources"):
            text, sources = result.to_fspy_with_sources(name=name)
        else:
            text, sources = result.to_fspy(name=name), None
        return ImportReport(language, text, sources, self.check(text))

    @_operation
    def hammer(self, issue: str, reasoner: str = "aspic", presumables=()) -> HammerReport:
        """Let ``reasoner``'s hammer construct arguments for ``issue`` and its
        contrary from the document's declarations and ``presumables`` (and
        every atomic proof and refutation), then register them and their
        debates here (tasks.org, aida-tweety-hammer-hook).  A registration or
        move the document refuses is skipped and noted."""
        from wrap.hammers import HammerNotFound, load_hammer, missing_hammer_message
        try:
            run = load_hammer(reasoner)
        except HammerNotFound:
            raise NotFound(missing_hammer_message(reasoner), stage="hammer")
        s = self.session
        declarations = {n: (getattr(d, "kind", "prop"), str(d)) for n, d in s.declarations.items()}
        try:
            result = run(declarations, list(presumables), issue)
        except ValueError as e:
            raise InvalidRequest(f"hammer: {e}", stage="hammer", cause=e)
        notes = list(getattr(result, "notes", []))
        arguments, debates = [], []
        for name, conclusion, term in result.registrations:
            try:
                self.register(name, conclusion, term)
                arguments.append(name)
            except AidaError as e:
                notes.append(f"{name} not registered: {e}")
        for name, onus, deb_issue, moves in result.debates:
            try:
                self.start_debate(name, deb_issue, onus)
            except AidaError as e:
                notes.append(f"debate {name} not started: {e}")
                continue
            for argument, verb, target, _comment in moves:
                try:
                    self.move(argument, verb, target)
                except AidaError as e:
                    notes.append(f"debate {name}: move {argument} skipped: {e}")
            try:
                self.close_debate()
                debates.append(name)
            except AidaError as e:
                # a debate whose opening was refused is dropped, not left open
                notes.append(f"debate {name} dropped: {e}")
                s.recording_debate = None
                s.debates.pop(name, None)
                if s.names.get(name) == "debate":
                    s.names.pop(name)
        return HammerReport(issue, reasoner, arguments, debates, notes, getattr(result, "text", ""))

    @_operation
    def set_typecheck(self, mode: str) -> Done:
        """``on`` replays each sub-debate once; ``expanded`` replays the
        whole unfolded term, the older and far larger check; ``off`` skips
        it (core/dc/typecheck.py)."""
        if mode not in ("on", "off", "expanded"):
            raise InvalidRequest(f"typecheck: on, off or expanded, not '{mode}'")
        self.session.typecheck_enabled = mode != "off"
        self.session.typecheck_expanded = mode == "expanded"
        return Done({"on": "on", "off": "off", "expanded": "on (the expanded term)"}[mode])

    @_operation
    def set_pipeline(self, mode: str) -> Done:
        """``shared`` (the default) works on the debate as named
        sub-debates; ``unfolded`` on the term unfolded from the document
        graph, the reference the shared route is tested against."""
        if mode not in ("shared", "unfolded"):
            raise InvalidRequest(f"pipeline: shared or unfolded, not '{mode}'")
        self.session.pipeline_unfolded = mode == "unfolded"
        return Done("unfolded term" if self.session.pipeline_unfolded else "shared debate")

    @_operation
    def set_subarguments(self, mode: str) -> Done:
        """At an exposed node whose statement is already bound: ``default``
        keeps the node's own derivation iff its argument has primacy,
        ``share`` never (the captured variable alone, the smallest term),
        ``preserve`` always, with a copy of the attackers where a scaffold
        binds the statement (core/dc/unfold.py).  The class of every
        verdict is the same under all three, and the labels but for the
        strict phase on a preserved copy (tests/test_unfold_exposure.py);
        the unfolded terms are not, so the caches are dropped."""
        if mode not in ("default", "share", "preserve"):
            raise InvalidRequest(f"subarguments: default, share or preserve, not '{mode}'")
        if self.session.subarguments != mode:
            self.session.subarguments = mode
            self.session.bump_revision()
        return Done({"default": "by primacy", "share": "shared (captured)",
                     "preserve": "preserved (kept on top of the captured)"}[mode])

    @_operation
    def set_undecided(self, mode: str) -> Done:
        """What credulous evaluation does with a scaffold its witness
        labelling leaves UNDEC: ``witness`` (default) resolves it as not
        accepted - as skeptical mode does - so the witness alone makes the
        credulous choices; ``credulous`` uses the old tiebreak, keeping an
        UNDEC supporter and dropping an UNDEC attack, which can return a
        value the witness does not support (core/comp/evaluate.py,
        ``UNDECIDED``).  Skeptical evaluation is the same under both."""
        if mode not in ("witness", "credulous"):
            raise InvalidRequest(f"undecided: witness or credulous, not '{mode}'")
        if self.session.undecided != mode:
            self.session.undecided = mode
            self.session.bump_revision()
        return Done({"witness": "not accepted (resolved as by the witness)",
                     "credulous": "the credulous tiebreak (keep supporters, drop attacks)"}[mode])

    @_operation
    def set_force(self, mode: str) -> Done:
        """``on`` (default): evaluation commits every scaffold to one wing,
        the top viable alternative; ``off``: a scaffold with more than one IN
        supporter or attacker stays undecided in the one normal form (the
        author 2026-11-25, tasks.org aida-evaluation-answer-selection)."""
        if mode not in ("on", "off"):
            raise InvalidRequest(f"force: on or off, not '{mode}'")
        value = mode == "on"
        if self.session.force != value:
            self.session.force = value
            self.session.bump_revision()
        return Done({"on": "every scaffold committed to one wing",
                     "off": "scaffolds with several IN wings left undecided"}[mode])

    def _issue_source(self, found):
        """The graph ``found``'s issue graph is taken from: the document
        graph, a debate's own graph (its scope), or None - compile from the
        term - when the term is an argument's own (refused by the document,
        so not in its graph).  Compiling from the term was selectable as
        `issue-graph term` until 2026-10-16 (tasks.org,
        aida-discuss-issue-graph-from-document)."""
        s = self.session
        if found.own_term or found.issue is None or self._registered_debate(found.debate):
            return None
        return s.debate_graph(found.debate) if found.debate is not None else s.graph

    @_operation
    def inventory(self) -> Inventory:
        """What the document holds (aida-cli-inventory-and-naming)."""
        s = self.session
        declarations = {name: (getattr(text, "kind", "") or "", str(text))
                        for name, text in s.declarations.items()}
        statements = set(s.graph.statements())
        arguments = [ArgumentInfo(name, arg.conclusion, bool(getattr(arg, "is_anti", False)),
                                  "statement" if s.names.get(name) == "statement" else "argument",
                                  bool(getattr(arg, "citable", False)),
                                  s.issue_of(arg) in statements)
                     for name, arg in s.arguments.items()]
        debates = [debate_info(d) for d in s.debates.values()]
        return Inventory(s.doc.logic_name, s.revision, declarations, arguments, debates, dict(s.names))

    # -- content -------------------------------------------------------------

    @_operation
    def command(self, text: str) -> Done:
        """A Fellowship command (``declare``, ``deny``, a logic toggle ...).
        A ``declare`` takes its names first, so a clash is refused before
        Fellowship sees it, and gives them back if Fellowship refuses it.
        While an extension is recorded, a ``declare``/``deny`` is the
        extension's own (``NAME__x``, in its session)."""
        extension = self._recording_extension()
        if extension is not None and text.split()[:1] in (["declare"], ["deny"]):
            return self._declare_in_extension(extension, text)
        try:
            state = self.session.send_top_level(text)
        except ProverError as e:
            raise ContentRefused(str(e), stage="prover", cause=e)
        return Done(text.strip(), state)

    @_operation
    def register(self, name: str, conclusion: str, proof_term: str, *, strict: bool = False) -> Done:
        """Register an argument from its proof term; with ``strict``,
        Fellowship also holds it as a theorem (or refuses it)."""
        from core.ac.grammar import Grammar, ProofTermTransformer
        from core.dc.argument import Argument
        from core.dc.cite import mark_citations
        s = self.session
        proof_term = Argument._normalize_pt_to_unicode(proof_term)
        try:
            body = ProofTermTransformer().transform(Grammar().parser.parse(proof_term))
        except Exception as e:
            raise InvalidRequest(f"register: cannot read the proof term: {e}", cause=e)
        # The first-order reading of the ambiguous constructors, strict: a
        # name the declarations do not account for is refused, not guessed
        # (tasks.org, aida-fo-resolve-unwired).
        extension = self._recording_extension()
        if extension is not None:
            return self._register_in_extension(extension, name, conclusion, body)
        from core.ac.resolve import resolve, ResolutionError
        try:
            body = resolve(body, s.declarations)
        except ResolutionError as e:
            raise InvalidRequest(f"register: {e}", cause=e)
        # A term typed as a string has lost its citation marks: a free leaf
        # naming a registered argument is a citation (core/dc/cite.py).
        mark_citations(body, lambda n: n in s.arguments and n != name)
        return self.register_body(name, conclusion, body, strict=strict)

    @_operation
    def register_body(self, name: str, conclusion: str, body, *, strict: bool = False) -> Done:
        """``register`` for a term already read: resolved, its citations
        marked.  A debate session receives its arguments this way
        (wrap/debate_session.py)."""
        from core.ac.ast import Mutilde
        from core.dc.argument import Argument
        s = self.session
        arg = Argument(s, name=name, conclusion=conclusion, is_anti=isinstance(body, Mutilde))
        arg.body = body
        try:
            # The name is checked before the replay: a strict one ends in
            # `qed`, which would otherwise let Fellowship silently replace a
            # clashing name.
            s.claim_name(name, "argument", dry_run=True)
            # Not `strict`: registered either way, and held by Fellowship if
            # it turns out closed - the same rule as `end argument`, and the
            # same argument discipline (wrap/registry.py).
            from wrap.registry import accept_argument
            arg.execute(declare=True if strict else "auto", preserve_input_body=True,
                        accept=accept_argument)
            s.register_argument(arg)
        except ProverError as e:
            raise ContentRefused(str(e), stage="register", cause=e)
        logger.info("Registered argument '%s' with conclusion '%s'%s.", arg.name, arg.conclusion,
                    " and declared it in Fellowship" if strict else "")
        return Done(f"Registered argument '{arg.name}' with conclusion '{arg.conclusion}'.", arg)

    @_operation
    def record_argument(self, name: str, conclusion: str, instructions: List[str], *,
                        anti: bool = False, demand_strict: bool = False) -> Done:
        """Record a whole argument at once: claim the name, replay the
        instructions, register it (``start argument ... end argument``; with
        ``demand_strict``, ``... qed``)."""
        from wrap.registry import start_recording, finish_recording, abandon
        current = {"name": name, "conclusion": conclusion, "instructions": list(instructions),
                   "is_anti": anti}
        try:
            start_recording(self.session, name, anti)
        except ProverError as e:
            raise ContentRefused(str(e), stage="record", cause=e)
        return self._finish(current, demand_strict)

    def _finish(self, current: dict, demand_strict: bool) -> Done:
        from wrap.registry import finish_recording, abandon
        from core.ac.syntax import SyntaxErrorInSource
        try:
            arg = finish_recording(self.session, current, demand_strict=demand_strict)
        except ProverError as e:
            abandon(self.session, current)
            raise ContentRefused(str(e), stage="record", cause=e)
        except SyntaxErrorInSource as e:
            # Fellowship has connectives AIDA's term language lacks: the
            # argument is refused in one line, not with a traceback
            # (tasks.org, aida-unsupported-connective-crash).
            abandon(self.session, current)
            raise ContentRefused(_unsupported_syntax(current["name"], e), stage="record", cause=e)
        verb = "proved" if demand_strict else "registered"
        return Done(f"'{arg.name}' {verb}: {arg.conclusion}.", arg)

    @_operation
    def finish_recording(self, current: dict, *, demand_strict: bool) -> Done:
        """Finish a recording the caller kept (the CLI's ``start argument``
        block, or a ``prove NAME`` refinement): replay and register it, or
        give its name back and raise."""
        return self._finish(current, demand_strict)

    @_operation
    def state(self, keyword: str, name: str, conclusion: str, *, anti: bool = False) -> Done:
        """State a claim (``theorem NAME : (P).`` and its kin): registered as
        an enthymeme that owes a proof."""
        from wrap.registry import state
        try:
            claim = state(self.session, anti, name, conclusion, keyword)
        except ProverError as e:
            raise ContentRefused(str(e), stage="state", cause=e)
        return Done(f"Stated {keyword} '{name}' : {conclusion}; `prove {name}` opens its proof.", claim)

    @_operation
    def prove(self, name: str, instructions: List[str], *, demand_strict: bool = True) -> Done:
        """Continue a statement or argument with more instructions and
        finish it (``prove NAME ... qed``), as one block."""
        from wrap.registry import reopen
        try:
            current = reopen(self.session, name)
        except ProverError as e:
            raise ContentRefused(str(e), stage="refine", cause=e)
        current["instructions"] = current["instructions"] + list(instructions)
        return self._finish(current, demand_strict)

    @_operation
    def decorate(self, name: str, template: str) -> Done:
        self.session.register_decoration(name, template)
        return Done(f"Decorated '{name}'.")

    @_operation
    def adopt(self, edge_name: str, name: str) -> Done:
        """Promote a strict edge a query showed (``graph`` or ``evaluate``)
        to a theorem Fellowship holds.  The closed term stored on the edge
        is replayed with ``qed``: Fellowship checks it again."""
        from core.dc.argument import Argument
        s = self.session
        seen = s.doc.strict_edges
        if edge_name not in seen:
            raise NotFound(f"no strict edge '{edge_name}' has been shown in this document; "
                           f"run `graph ARG` for the argument whose graph has it.", stage="adopt")
        issue_name, edge, conclusion = seen[edge_name]
        if self._registered(issue_name) is not None:
            raise Refused(f"'{edge_name}' is a strict edge of registered debate '{issue_name}', in "
                          f"the debate's own names and session; it cannot become a theorem of "
                          f"the document.", stage="adopt")
        try:
            s.claim_name(name, "argument", dry_run=True)
            arg = Argument(s, name=name, conclusion=conclusion, is_anti=edge.target_side == "context")
            arg.body = copy.deepcopy(edge.term)
            # No argument discipline here: a strict edge of a debate may be
            # classical (Peirce's s1*), and adopting it is how a debate's
            # result becomes a theorem.  Fellowship checks it; the compiler
            # reads a theorem as a strict leaf (aida-rational-closure).
            arg.execute(declare=True, preserve_input_body=True, accept=s.require_compilable)
            s.register_argument(arg)
        except ProverError as e:
            logger.warning("Adopting '%s' as '%s' refused: %s", edge_name, name, e)
            raise ContentRefused(str(e), stage="adopt", cause=e)
        logger.info("Adopted '%s' (from the issue graph of '%s') as the theorem '%s' : %s.",
                    edge_name, issue_name, name, conclusion)
        return Done(f"Adopted as '{name}' : {conclusion}; `axiom {name}` cites it.", arg)

    # -- debates -------------------------------------------------------------

    @_operation
    def start_debate(self, name: str, issue: str, onus: str = "pro", scope: str = "closed") -> Done:
        from core.dc.debate import Debate, DebateError
        s = self.session
        if s.recording_debate is not None:
            raise ContentRefused(f"debate '{s.recording_debate}' is still being recorded; "
                                 f"close it with `cedat tempus.` first.", stage="debate")
        try:
            debate = Debate(name, issue, onus, scope)
            debate.issue                       # refuse an unreadable issue before claiming the name
            s.register_debate(debate)
        except (DebateError, ValueError) as e:
            raise InvalidRequest(str(e), stage="debate", cause=e)
        except ProverError as e:
            raise ContentRefused(str(e), stage="debate", cause=e)
        s.recording_debate = name
        logger.info("Recording debate '%s' (%s, %s scope) about %s.", name, onus, scope,
                    f":{issue}" if onus == "pro" else f"{issue}:")
        return Done(f"Recording debate '{name}'.", debate)

    @_operation
    def move(self, argument: str, verb: Optional[str] = None, target: Optional[str] = None) -> Done:
        """A move of the debate being recorded: ``argument`` joins its
        scope; with ``verb``, checked against ``target``."""
        from dataclasses import replace
        from core.dc.debate import Move, DebateError, VERBS, check_opening, check_move
        s = self.session
        name = s.recording_debate
        if name is None:
            raise ContentRefused(f"`{argument}` is a debate move, but no debate is being recorded.",
                                 stage="debate")
        if verb is not None and verb not in VERBS:
            raise InvalidRequest(f"unknown verb '{verb}' (one of {', '.join(VERBS)})", stage="debate")
        if self._registered_debate(s.debates[name]):
            return self._move_in_extension(s.debates[name], argument, verb, target)
        move = Move(argument, verb, target)
        debate = s.debates[name]
        graph = s.debate_graph(replace(debate, moves=debate.moves + [move], _term=None))

        def statement_of(argument_name):
            arg = s.arguments.get(argument_name)
            if arg is None or getattr(arg, "composed", False):
                return None
            return s.issue_of(arg)

        try:
            if not debate.moves:
                if verb is not None or target is not None:
                    raise DebateError(f"debate '{name}': the opening move is an argument alone: "
                                      f"`{argument}.`")
                check_opening(debate, graph, argument, statement_of)
            else:
                check_move(debate, graph, move, statement_of)
        except DebateError as e:
            raise ContentRefused(str(e), stage="debate", cause=e)
        debate.moves.append(move)
        logger.info("Debate '%s', move %d: %s", name, len(debate.moves), move)
        return Done(f"Debate '{name}', move {len(debate.moves)}: {move}", move)

    @_operation
    def close_debate(self) -> Done:
        s = self.session
        name = s.recording_debate
        if name is None:
            raise ContentRefused("cedat tempus: no debate is being recorded.", stage="debate")
        debate = s.debates[name]
        if not debate.moves:
            raise ContentRefused(f"debate '{name}' has no move yet; open it with an argument.",
                                 stage="debate")
        if self._registered_debate(debate):
            debate.debate_session.close_debate()
        debate.finished = True
        s.recording_debate = None
        logger.info("Debate '%s' recorded: %d move(s).", name, len(debate.moves))
        return Done(f"Debate '{name}' recorded: {len(debate.moves)} move(s).", debate)

    # -- registered debates (tasks.org, aida-registered-debates) ---------------

    @_operation
    def register_debate(self, name: str, issue: str, term: str, declarations=(), *,
                        legacy: bool = False) -> Done:
        """Register a debate by its term: ``declarations`` are its own (all
        local, renamed ``NAME__x``; what it shares with the document is
        declared there before), ``legacy`` rewrites the deprecated scaffold
        shapes first (core/dc/shapes.py).  The term is type-checked in the
        debate's own session (wrap/debate_session.py) and is the debate's
        record: its graph is compiled from it here, once.  The onus is the
        term's side: a proof of ISSUE is pro, a refutation con."""
        from core.ac.ast import Mutilde
        from core.ac.grammar import Grammar, ProofTermTransformer
        from core.ac.resolve import resolve, ResolutionError
        from core.comp.adf_label import grounded_labels
        from core.dc.argument import Argument
        from core.dc.debate import RegisteredDebate
        from core.dc.shapes import modernise_scaffolds
        from core.dc.strict import compile_issue
        from wrap.debate_session import DebateSession, DebateSessionError, local_spec
        from wrap.prefix import local_name, rename_text
        s = self.session
        refusal = self._logic_refusal()
        if refusal:
            raise LogicRefused(refusal, stage="register debate")
        try:
            s.claim_name(name, "debate", dry_run=True)
            s.reserve_prefix(name, dry_run=True)
        except ProverError as e:
            raise ContentRefused(str(e), stage="register debate", cause=e)
        try:
            body = ProofTermTransformer().transform(
                Grammar().parser.parse(Argument._normalize_pt_to_unicode(term)))
        except Exception as e:
            raise InvalidRequest(f"register debate: cannot read the term: {e}", cause=e)
        try:
            spec, (body,), local = local_spec(s, name, declarations, [body])
            issue = rename_text(issue, local)
        except (DebateSessionError, ValueError) as e:
            raise InvalidRequest(f"register debate: {e}", stage="register debate", cause=e)
        if legacy:
            body = modernise_scaffolds(body, set(s.declarations) | set(local.values()))
        onus = "con" if isinstance(body, Mutilde) else "pro"
        if canonical_prop(body.prop or "") != canonical_prop(issue):
            raise InvalidRequest(f"register debate: the term {'refutes' if onus == 'con' else 'proves'} "
                                 f"'{body.prop}', not the issue '{issue}'.", stage="register debate")
        debate_session = DebateSession(s, spec, name=name)
        try:
            child = debate_session.session
            body = resolve(body, child.declarations)
            given = Argument(child, name=local_name(name, "term"), conclusion=issue,
                             is_anti=onus == "con")
            given.body = body
            given.execute(preserve_input_body=True)       # the type check, and enrichment
            graph = compile_issue(given.body, name, strict_names=child.declarations.keys(),
                                  strict_kinds=declaration_kinds(child.declarations))
        except DebateSessionError as e:
            debate_session.close()
            raise ContentRefused(str(e), stage="register debate", cause=e)
        except ResolutionError as e:
            debate_session.close()
            raise InvalidRequest(f"register debate: {e}", stage="register debate", cause=e)
        except ProverError as e:
            debate_session.close()
            raise ContentRefused(f"register debate: Fellowship refused the term of '{name}': {e}",
                                 stage="register debate", cause=e)
        except (DebateCompileError, FirstOrderNotSupported) as e:
            debate_session.close()
            raise CompileRefused(f"register debate: {e}", stage="register debate", cause=e)
        try:
            labels = grounded_labels(graph)
        except AdfBddNotFound as e:
            logger.warning("Debate '%s' registered without labels: %s", name, e)
            labels = None
        debate = RegisteredDebate(name, issue, onus, "closed", finished=True, given_term=given.body,
                                  record_graph=graph, record_labels=labels,
                                  debate_session=debate_session, local=local, legacy=legacy)
        s.register_debate(debate)
        s.reserve_prefix(name)
        logger.info("Registered debate '%s' (%s) about %s: %d edge(s) over %d statement(s).",
                    name, onus, issue, len(graph.edges), len(graph.nodes))
        self._extract(debate)
        self._round_trip(debate)
        return Done(f"Registered debate '{name}' ({onus}) about {issue}: "
                    f"{len(debate.extracted)} argument(s).", debate)

    def _round_trip(self, debate) -> None:
        """Compare the term a registered debate was given with the term its
        extracted arguments unfold to in its session (core/dc/roundtrip.py);
        a difference is a warning, and the debate stays usable."""
        from core.comp.adf_label import grounded_labels
        from core.dc.roundtrip import compare
        from core.dc.unfold import UnfoldError
        child = debate.debate_session.session
        inner = child.debates.get(debate.name)
        if inner is None:
            return                              # no moves: nothing to unfold
        try:
            recompiled = child.debate_term(inner)
            graph = Service.of(child).graph(debate.name).graph
            labels = grounded_labels(graph)
        except (AidaError, UnfoldError, AdfBddNotFound) as e:
            logger.warning("Debate '%s': its arguments could not be unfolded again: %s",
                           debate.name, e)
            return
        debate.roundtrip = compare(debate.given_term, recompiled,
                                   given_graph=debate.record_graph, recompiled_graph=graph,
                                   given_labels=debate.record_labels, recompiled_labels=labels)
        if not debate.roundtrip.literal:
            logger.warning("Debate '%s': %s.", debate.name, debate.roundtrip.describe())

    def _extract(self, debate) -> None:
        """Cut a registered debate's arguments out of its term
        (core/dc/extract.py), register them in its session under the
        argument discipline, and make them the moves of the debate there,
        in their ranks.  An argument the session refuses is a warning: the
        others stay usable."""
        from core.dc.debate import Move
        from core.dc.extract import extract_arguments
        child = debate.debate_session.session
        extracted, _ = extract_arguments(debate.given_term, debate.name,
                                         strict_names=child.declarations.keys(),
                                         strict_kinds=declaration_kinds(child.declarations))
        for argument in extracted:
            try:
                debate.debate_session.register(argument.name, _command_conclusion(argument.conclusion),
                                               argument.body)
            except AidaError as e:
                debate.refused[argument.name] = str(e)
                logger.warning("Debate '%s': argument %s (edge %s) not taken into its session: %s",
                               debate.name, argument.name, argument.edge, e)
                continue
            debate.extracted[argument.edge] = argument.name
        moves = [a.name for a in extracted if a.name in debate.extracted.values()]
        if not moves or extracted[0].name not in moves:
            logger.warning("Debate '%s' has no opening argument; it has no moves.", debate.name)
            return
        debate.debate_session.start_debate(debate.name, debate.issue_prop, debate.onus,
                                           [(name, None, None) for name in moves])
        debate.debate_session.close_debate()
        debate.moves = [Move(name) for name in moves]
        logger.info("Debate '%s': %d argument(s) cut from its term, %d move(s).",
                    debate.name, len(extracted), len(moves))

    @_operation
    def import_debate(self, name: str, language: str, source: Optional[str] = None, *,
                      data: Any = None, base_dir: Optional[str] = None) -> Done:
        """``register debate NAME import LANGUAGE "SOURCE".``: run the
        importer for ``language`` on SOURCE - a JSON file, or a file of the
        language itself if the importer reads one (wrap/importers.py,
        ``load_source_reader``) - or on ``data`` already read, and register
        what it writes into this document: the declarations the debate
        shares (one the document already has, identically, is reused) and
        one ``register debate NAME`` block.  The importer's provenance is
        kept on the debate, with each extracted argument's binders mapped
        to the source.  A relative SOURCE is read from ``base_dir`` (the
        running script's directory) if given."""
        import json
        import os
        from wrap.importers import (ImporterNotFound, SourceImportError, load_importer,
                                    load_source_reader, missing_importer_message)
        from wrap.interpreter import Interpreter
        try:
            translate = load_importer(language)
        except ImporterNotFound:
            raise NotFound(missing_importer_message(language), stage="import")
        path = None
        try:
            if data is not None:
                result = translate(data)
            elif source is None:
                raise InvalidRequest("import: give a source or the data.", stage="import")
            else:
                path = source if os.path.isabs(source) or not base_dir else os.path.join(base_dir, source)
                if path.lower().endswith(".json"):
                    with open(path, encoding="utf-8") as handle:
                        result = translate(json.load(handle))
                else:
                    reader = load_source_reader(language)
                    if reader is None:
                        raise InvalidRequest(
                            f"import: the {language} importer reads its JSON only, and '{source}' "
                            f"is not a .json file; give the JSON.", stage="import")
                    result = reader(path)
        except OSError as e:
            raise NotFound(f"import: cannot read '{source}': {e}", stage="import", cause=e)
        except json.JSONDecodeError as e:
            raise InvalidRequest(f"import: '{source}' is not JSON: {e}", stage="import", cause=e)
        except SourceImportError as e:
            raise ContentRefused(f"import: {e}", stage="import", cause=e)
        if hasattr(result, "to_fspy_with_sources"):
            text, sources = result.to_fspy_with_sources(name=name)
        else:
            text, sources = result.to_fspy(name=name), None
        units = self._imported_units(text, name, language)
        interpreter = Interpreter(self.session)
        for unit in units:
            outcome = interpreter.execute(unit)
            if outcome.status in ("refused", "error", "fatal"):
                raise ContentRefused(f"import: the {language} importer's `{outcome.text}` was "
                                     f"refused: {outcome.message}", stage="import", cause=outcome.error)
        debate = self._registered(name)
        if debate is None:
            raise ContentRefused(f"import: the {language} importer registered no debate '{name}'.",
                                 stage="import")
        debate.provenance = self._provenance(debate, language, source, text, sources)
        logger.info("Imported debate '%s' from %s (%s).", name, source or "data", language)
        return Done(f"Imported debate '{name}' from {source or 'data'} ({language}): "
                    f"{len(debate.extracted)} argument(s).", debate)

    def _imported_units(self, text: str, name: str, language: str) -> list:
        """The importer's text as units to run: only shared declarations,
        decorations and one `register debate NAME` block; a shared
        declaration of what the document already declares identically is
        dropped, a conflicting one refused."""
        from wrap.prefix import parse_declaration
        from wrap.syntax import Command, SyntaxRefused, Unit, parse, parse_units
        units, opened, inside = [], 0, False
        for unit in parse_units(text):
            if isinstance(unit, SyntaxRefused):
                raise ContentRefused(f"import: the {language} importer wrote `{unit.text}`, which "
                                     f"does not parse: {unit}", stage="import")
            if isinstance(unit, Unit) or inside:
                units.append(unit)
                inside = inside and not (isinstance(unit, Command) and unit.kind == "close_debate")
                continue
            if unit.kind == "register_debate":
                if unit["name"] != name or opened:
                    raise ContentRefused(f"import: the {language} importer must register exactly one "
                                         f"debate, '{name}'; it wrote `{unit.text}`.", stage="import")
                opened, inside = opened + 1, True
                units.append(unit)
            elif unit.kind == "decorate":
                units.append(unit)
            elif unit.kind == "opaque" and unit["word"] in ("declare", "deny"):
                kept = self._shared_declaration(unit.text, language)
                if kept is not None:
                    units.append(parse(kept, unit.span))
            else:
                raise ContentRefused(f"import: the {language} importer may declare what the debate "
                                     f"shares and register it; not `{unit.text}`.", stage="import")
        if not opened:
            raise ContentRefused(f"import: the {language} importer wrote no `register debate {name}` "
                                 f"block.", stage="import")
        return units

    def _shared_declaration(self, text: str, language: str) -> Optional[str]:
        """A shared declaration without the names the document already
        declares as it does (None if that is all of them)."""
        from wrap.prefix import parse_declaration
        declarations = self.session.declarations
        try:
            verb, names, typ = parse_declaration(text + ".")
        except ValueError:
            return text
        new = []
        for n in names:
            held = declarations.get(n)
            if held is None:
                new.append(n)
                continue
            wanted = typ.strip()
            same = (str(held).strip() == wanted if getattr(held, "kind", "") == "sort"
                    else _same_statement(str(held), wanted.strip("()")))
            if not same:
                raise ContentRefused(f"import: the {language} importer declares {n} : {wanted}, but "
                                     f"the document declares {n} : {held}.", stage="import")
        if not new:
            return None
        return f"{verb} {', '.join(new)} : {typ}"

    def _provenance(self, debate, language, source, text, sources) -> dict:
        """The importer's provenance, kept with the text it is about, and
        each extracted argument's binders mapped to their source nodes."""
        binders = dict((sources or {}).get("binders") or {})
        child = debate.debate_session.session
        per_argument = {}
        for argument in debate.extracted.values():
            body = getattr(child.arguments.get(argument), "body", None)
            found = {n: binders[n] for n in _binder_names(body) if n in binders}
            if found:
                per_argument[argument] = found
        return {"language": language, "source": source, "text": text,
                "blocks": list((sources or {}).get("blocks") or []), "binders": binders,
                "arguments": per_argument}

    def _registered(self, target) -> Optional[Any]:
        """The registered debate ``target`` names, or None."""
        from core.dc.debate import RegisteredDebate
        target = self._as_target(target)
        debate = self.session.debates.get(target.text) if target.kind == "debate" else None
        return debate if isinstance(debate, RegisteredDebate) else None

    def _extension(self, target) -> Optional[Any]:
        """The extension ``target`` names, or None."""
        debate = self._registered(target)
        return debate if debate is not None and debate.extension else None

    def _recording_extension(self) -> Optional[Any]:
        """The extension being recorded, or None."""
        name = getattr(self.session, "recording_debate", None)
        return self._extension(Target("debate", name)) if name else None

    @staticmethod
    def _in_session(debate) -> "Service":
        return Service.of(debate.debate_session.session)

    @_operation
    def start_extension(self, name: str, parent: str) -> Done:
        """``debate NAME extends PARENT.``: a new debate that starts where
        the registered debate (or extension) ``parent`` is - its
        declarations, arguments and moves, in a session of its own - and
        takes moves, arguments and declarations of its own until
        ``cedat tempus.``.  The parent is not changed."""
        from core.dc.debate import RegisteredDebate
        from wrap.debate_session import DebateSession, DebateSessionError, DebateSpec
        s = self.session
        refusal = self._logic_refusal()
        if refusal:
            raise LogicRefused(refusal, stage="debate")
        if s.recording_debate is not None:
            raise ContentRefused(f"debate '{s.recording_debate}' is still being recorded; "
                                 f"close it with `cedat tempus.` first.", stage="debate")
        base = self._registered(parent)
        if base is None:
            raise NotFound(f"no registered debate '{parent}' to extend.", stage="debate")
        if not base.finished:
            raise ContentRefused(f"debate '{parent}' is still being recorded.", stage="debate")
        try:
            s.claim_name(name, "debate", dry_run=True)
            s.reserve_prefix(name, dry_run=True)
        except ProverError as e:
            raise ContentRefused(str(e), stage="debate", cause=e)
        spec = base.debate_session.spec
        debate_session = DebateSession(s, DebateSpec(list(spec.declarations), list(spec.arguments),
                                                     dict(spec.decorations)), name=name)
        try:
            debate_session.start_debate(name, base.issue_prop, base.onus,
                                        [(m.argument, m.verb, m.target) for m in base.moves])
        except (DebateSessionError, AidaError) as e:
            debate_session.close()
            raise ContentRefused(f"debate '{name}' could not start from '{parent}': {e}",
                                 stage="debate", cause=e)
        debate = RegisteredDebate(name, base.issue_prop, base.onus, "closed", moves=list(base.moves),
                                  debate_session=debate_session, parent=base.name)
        s.register_debate(debate)
        s.reserve_prefix(name)
        s.recording_debate = name
        logger.info("Extending debate '%s' as '%s': %d move(s) taken over.",
                    parent, name, len(base.moves))
        return Done(f"Extending debate '{parent}' as '{name}'.", debate)

    def _move_in_extension(self, debate, argument, verb, target) -> Done:
        """A move of an extension: names an argument of its session (the
        parent's included), one it registered (``NAME__x``, or just ``x``),
        or a document argument, which is first brought into its session."""
        from core.dc.debate import Move
        from wrap.debate_session import DebateSessionError
        from wrap.prefix import local_name
        child = debate.debate_session.session

        def resolve(n):
            if n is None or n in child.arguments:
                return n
            if local_name(debate.name, n) in child.arguments:
                return local_name(debate.name, n)
            if n in self.session.arguments:
                try:
                    debate.debate_session.take_from_document(n)
                except DebateSessionError as e:
                    raise ContentRefused(str(e), stage="debate", cause=e)
            return n

        argument, target = resolve(argument), resolve(target)
        done = debate.debate_session.move(argument, verb, target)
        debate.moves.append(Move(argument, verb, target))
        return done

    def _register_in_extension(self, debate, name, conclusion, body) -> Done:
        """``register`` while an extension is recorded: the argument is the
        extension's own, ``NAME__x`` in its session; its term may name the
        extension's own declarations as written."""
        from core.ac.resolve import resolve, ResolutionError
        from core.dc.cite import mark_citations
        from wrap.prefix import local_name, rename_term, rename_text
        child = debate.debate_session.session
        body = rename_term(body, debate.local)
        conclusion = rename_text(conclusion, debate.local)
        full = local_name(debate.name, name)
        try:
            body = resolve(body, child.declarations)
        except ResolutionError as e:
            raise InvalidRequest(f"register: {e}", cause=e)
        mark_citations(body, lambda n: n in child.arguments)
        try:
            argument = debate.debate_session.register(full, conclusion, body)
        except AidaError:
            raise
        debate.local[name] = full
        return Done(f"Registered argument '{full}' in debate '{debate.name}' with conclusion "
                    f"'{argument.conclusion}'.", argument)

    def _declare_in_extension(self, debate, text: str) -> Done:
        """A declaration while an extension is recorded: its own, renamed."""
        from wrap.debate_session import DebateSessionError
        from wrap.prefix import local_name, parse_declaration, rename_text
        try:
            verb, names, typ = parse_declaration(text)
            mapping = {n: local_name(debate.name, n) for n in names}
            command = (f"{verb} {', '.join(mapping[n] for n in names)} : "
                       f"{rename_text(typ, {**debate.local, **mapping})}.")
        except ValueError as e:
            raise InvalidRequest(str(e), stage="prover", cause=e)
        try:
            debate.debate_session.declare(command)
        except DebateSessionError as e:
            raise ContentRefused(str(e), stage="prover", cause=e)
        debate.local.update(mapping)
        return Done(command, None)

    def movable(self, word: str) -> bool:
        """Whether ``word`` names something the debate being recorded can
        move: a document argument, or, for an extension, an argument of
        its session."""
        from wrap.prefix import local_name
        if word in self.session.arguments:
            return True
        extension = self._recording_extension()
        if extension is None:
            return False
        child = extension.debate_session.session
        return word in child.arguments or local_name(extension.name, word) in child.arguments

    def keep_in_extension(self, name: str, argument) -> None:
        """An argument recorded as a block into the extension being
        recorded: kept in its spec and its own names."""
        from wrap.debate_session import ArgumentSpec
        extension = self._recording_extension()
        extension.debate_session.spec.arguments.append(
            ArgumentSpec(argument.name, argument.conclusion, copy.deepcopy(argument.body)))
        extension.local[name] = argument.name

    @staticmethod
    def _registered_debate(debate) -> bool:
        from core.dc.debate import RegisteredDebate
        return isinstance(debate, RegisteredDebate)

    def _debate_context(self, target) -> Optional[Any]:
        """The debate a command on an argument is answered in: the one being
        recorded, so that its debate is built from the debate's scope (a
        closed debate's moves and citations; an open debate's document)
        ordered by its moves.  None outside a debate, for anything but an
        argument the document has, and for a debate registered by its term
        or an extension (their commands go to their own session).  An
        argument a closed debate does not hear is refused, not answered
        from the document."""
        s = self.session
        name = getattr(s, "recording_debate", None)
        target = self._as_target(target)
        if name is None or target.kind != "argument" or s.get_argument(target.text) is None:
            return None
        debate = s.debates.get(name)
        if debate is None or self._registered_debate(debate):
            return None
        scope = s.debate_scope(debate)
        if scope is not None and target.text not in scope:
            raise Refused(f"'{target.text}' is not in the scope of debate '{name}' (closed: its "
                          f"moves and the arguments they cite). Move or cite it, or ask after "
                          f"`cedat tempus.`, which answers from the document.", stage="debate")
        return debate

    def _debate_key(self, debate) -> tuple:
        """What a debate-context cache entry is valid for."""
        return (self.session.revision, tuple(str(m) for m in debate.moves))

    def _context_issue(self, target: Target, arg, debate) -> IssueTerm:
        """``issue_term`` for an argument in the debate being recorded
        (``_debate_context``): the term unfolded for it from the debate's
        scope and in its order, type-checked by replaying it whole, as a
        debate's term is.  It has no shared form."""
        from core.dc.unfold import UnfoldError
        s = self.session
        refusal = self._logic_refusal()
        if refusal:
            raise LogicRefused(refusal, stage="graph")
        issue = s.issue_of(arg)
        graph = s.debate_graph(debate)
        if issue not in set(graph.statements()):
            logger.warning("'%s' is not in the graph of debate '%s'; using its own term.",
                           arg.name, debate.name)
            return IssueTerm(target, arg, debate, issue, arg.body, None, own_term=True)
        try:
            term = s.debate_argument_term(debate, arg)
        except UnfoldError as e:
            logger.warning("Unfolding refused for '%s' in debate '%s': %s", arg.name, debate.name, e)
            raise UnfoldRefused(str(e), stage="graph", cause=e)
        if s.typecheck_enabled:
            from core.dc.typecheck import typecheck, TypeCheckFailed
            try:
                typecheck(s, term, arg.name, graph.nodes.get(issue[0], issue[0]), issue[1] == "context")
            except TypeCheckFailed as e:
                logger.warning("Type check failed for '%s' in debate '%s': %s", arg.name, debate.name, e)
                raise TypeCheckRefused(str(e), stage="graph", cause=e)
        return IssueTerm(target, arg, debate, issue, term, None)

    def _vocabulary(self, target):
        """The declarations and decorations ``target`` is written in: a
        registered debate's session's, the document's otherwise."""
        debate = self._registered(target)
        if debate is not None:
            child = debate.debate_session.session
            return child.declarations, child.decorations
        return self.session.declarations, self.session.decorations

    def display_names(self, target) -> Dict[str, str]:
        """How a registered debate shows its own names: {DEBATE__x: x} where
        ``x`` is taken neither in the document nor in the debate's session
        (wrap/prefix.py).  Empty for any other target."""
        from collections import Counter
        from wrap.prefix import prefix
        debate = self._registered(target)
        if debate is None:
            return {}
        owners = []                             # the debate, then what it extends
        while debate is not None and debate.name not in owners:
            owners.append(debate.name)
            debate = self._registered(debate.parent) if debate.parent else None
        names = set(self.session.names) | set(self.session.declarations)
        session = self._registered(target).debate_session
        if session.alive:
            names |= set(session.session.declarations) | set(session.session.arguments)
        names |= {n for owner in owners for n in self._registered(owner).local.values()}
        local = {n: n[len(prefix(owner)):] for n in names for owner in owners
                 if n.startswith(prefix(owner))}
        taken = names - set(local)
        twice = {short for short, k in Counter(local.values()).items() if k > 1}
        return {n: short for n, short in local.items() if short not in taken and short not in twice}

    def _evaluate_registered(self, debate, target, mode, semantics, base, witness, favour):
        """``evaluate`` on a registered debate: from its given term, with the
        declarations of its session; kept for good."""
        from core.comp.evaluate import evaluate_debate, evaluate_witnesses, EvaluationRefused
        if favour:
            raise InvalidRequest("'favour' needs an argument; a registered debate has none yet.",
                                 stage="evaluate")
        s = self.session
        child = debate.debate_session.session
        key = (mode, semantics, base, witness, s.undecided)
        common = dict(strict_names=child.declarations.keys(),
                      strict_kinds=declaration_kinds(child.declarations),
                      base=base, semantics=semantics, source=None, undecided=s.undecided)
        if key not in debate.evaluations:
            term = copy.deepcopy(debate.given_term)
            try:
                if witness == "all":
                    debate.evaluations[key] = evaluate_witnesses(term, debate.name, **common)
                else:
                    debate.evaluations[key] = evaluate_debate(term, debate.name, mode=mode,
                                                              witness=witness, **common)
            except AdfBddNotFound as e:
                raise LabellerMissing(str(e), stage="evaluate", cause=e)
            except (EvaluationRefused, DebateCompileError, FirstOrderNotSupported) as e:
                raise EvaluationFailed(str(e), stage="evaluate", cause=e)
        if witness == "all":
            results, _ = debate.evaluations[key]
            if results:
                debate.labelled_nf = results[-1][1]
            return WitnessEvaluations(target, semantics, base, list(results))
        nf, nf_class, sigma, graph = debate.evaluations[key]
        debate.labelled_nf = nf
        return Evaluation(target, mode, semantics, base, witness, favour, nf, nf_class, sigma, graph)

    # -- the issue of a target -----------------------------------------------

    @_operation
    def issue_term(self, target, *, want_term: bool = True) -> IssueTerm:
        """The debate about ``target``: its issue, its shared form and, if
        ``want_term`` or the type check needs it, the term unfolded from the
        document graph - the canonical shape with the argument on top of its
        supporter stack (aida-unfold-entrypoints), cached until the document
        changes.  An argument the document refused at registration falls
        back to its own term (``own_term``), with a warning.  Every unfolded
        term is type-checked (the type oracle), unless `typecheck off`."""
        from core.dc.unfold import UnfoldError
        s = self.session
        target = self._as_target(target)
        name = target.text
        extension = self._extension(target)
        if extension is not None:
            return self._in_session(extension).issue_term(name, want_term=want_term)
        if target.kind == "document":
            raise InvalidRequest("'document' has no issue; name an argument, a debate or an issue.")
        if target.kind == "debate":
            return self._debate_issue(target, s.debates[name])
        if target.kind == "issue":
            arg, issue = None, target.issue
        else:
            arg = s.get_argument(name)
            if not arg:
                raise NotFound(f"Argument '{name}' not found.")
            if not arg.executed:
                arg.execute()
            debate = self._debate_context(target)
            if debate is not None:
                return self._context_issue(target, arg, debate)
            issue = s.issue_of(arg)
        document = s.graph
        refusal = self._logic_refusal()
        if refusal:
            logger.warning("Debate commands refused in %s for '%s'.", s.doc.logic_name, name)
            raise LogicRefused(refusal, stage="graph")
        if _pipeline_logger.isEnabledFor(logging.DEBUG) and arg is not None:
            from pres.gen import pres_tree
            _pipeline_logger.debug("issue: '%s' is about %s; the document has %d edge(s)",
                                   name, f"{document.nodes.get(issue[0], arg.conclusion)}[{issue[1][0]}]",
                                   len(document.edges))
            artifact(_pipeline_logger, "issue: the term '%s' was registered with (before unfolding)" % name,
                     pres_tree(arg.body))
        if arg is not None and issue not in set(document.statements()):
            logger.warning("'%s' is not in the document graph; using its own term.", name)
            _pipeline_logger.debug("issue: NOT unfolded and NOT type-checked - the issue is not in "
                                   "the document, so '%s' is evaluated as it was registered", name)
            return IssueTerm(target, arg, None, issue, arg.body, None, own_term=True)
        # Discourse referents (tasks.org, aida-discourse-referents) are
        # instantiated where a referent statement is unfolded, which the
        # shared form does not do yet: such a debate is type-checked whole
        # on the unfolded route, and refused on the shared one.
        reached = document.reachable(issue)
        # an argument with a referent environment, an open choice, or an
        # instance of a generic argument (tasks.org,
        # aida-referents-instantiation)
        reaching = [e for e in document.edges if (e.target_key, e.target_side) in reached]
        referents = (any("w#" in key for key, _side in reached)
                     or any(e.generic is not None for e in reaching)
                     or any(e.name.split(".")[0] in document.referent_envs for e in reaching))
        # A statement in a context (a site under a first-order binder) is
        # reached by weakening, which only the unfolded route follows:
        # such a debate is evaluated from its unfolded term on either
        # pipeline (tasks.org, aida-discourse-referents).
        contexts = any(key.startswith("[") or "r#" in key for key, _side in reached)
        if referents and not s.pipeline_unfolded:
            raise UnfoldRefused(
                f"the debate about '{document.nodes.get(issue[0], issue[0])}' reaches a statement "
                f"with a discourse referent, which only the unfolded route instantiates: use "
                f"`pipeline unfolded.`", stage="graph")
        try:
            if referents or contexts:
                shared = None
            elif s.pipeline_unfolded:
                # Built for the per-definition type check only: the term
                # evaluated on this route is the unfolded one, which narrates
                # its own unfolding, so the sharing builder stays quiet.
                unfold_log = logging.getLogger("core.dc.unfold")
                was_disabled, unfold_log.disabled = unfold_log.disabled, True
                try:
                    shared = s.shared_debate(issue, arg)
                finally:
                    unfold_log.disabled = was_disabled
            else:
                shared = s.shared_debate(issue, arg)
        except UnfoldError as e:
            logger.warning("Unfolding refused for '%s': %s", name, e)
            raise UnfoldRefused(str(e), stage="graph", cause=e)
        if _pipeline_logger.isEnabledFor(logging.DEBUG) and not s.pipeline_unfolded and shared:
            artifact(_pipeline_logger, "issue: the debate as named sub-debates", shared.to_text(tree=True))
        expanded_check = s.typecheck_enabled and (s.typecheck_expanded or shared is None)
        term = None
        if want_term or expanded_check:
            try:
                # the term the shared form expands to (core/dc/share.py)
                term = s.unfolded_term(arg) if arg is not None else None
                if term is None:                # an issue, or an argument without an edge
                    term = s.issue_term(issue)
            except UnfoldError as e:
                logger.warning("Unfolding refused for '%s': %s", name, e)
                raise UnfoldRefused(str(e), stage="graph", cause=e)
        if s.typecheck_enabled:
            # The type oracle: the debate must replay through Fellowship
            # (core/dc/typecheck.py).  `typecheck off` skips it.
            from core.dc.typecheck import typecheck, typecheck_shared, TypeCheckFailed
            # Fellowship names the replayed theorems after the target, and an
            # issue target ("issue B:") is no identifier.
            check_name = re.sub(r"\W+", "_", name).strip("_") if arg is None else name
            try:
                if expanded_check:
                    # the referents the term carries: the root's and the
                    # open choices of the arguments placed in it
                    from core.dc.debate_graph import referent_scope
                    from core.ac import referents as referents_mod
                    scope = dict(referent_scope(term))
                    for n, srt in document.contexts.get(issue[0]) or ():
                        if referents_mod.is_referent(n) and srt:
                            scope.setdefault(n, srt)
                    env = ", ".join(f"{n}:{srt}" for n, srt in sorted(scope.items())) or None
                    typecheck(s, term, check_name, document.nodes.get(issue[0], issue[0]),
                              issue[1] == "context", referents=env)
                else:
                    # One replay per sub-debate instead of one of the whole
                    # unfolded term (tasks.org, aida-shared-subarguments, stage 2).
                    typecheck_shared(s, shared, check_name, s.typechecked())
            except TypeCheckFailed as e:
                logger.warning("Type check failed for '%s': %s", name, e)
                raise TypeCheckRefused(str(e), stage="graph", cause=e)
        return IssueTerm(target, arg, None, issue, term, shared)

    def _unfolded(self, found: IssueTerm):
        """The unfolded term of ``found`` - its argument's, biased towards
        it, or the issue's canonical one: what its shared form expands to,
        and the reference the shared route falls back to."""
        s = self.session
        term = s.unfolded_term(found.argument) if found.argument is not None else None
        return term if term is not None else s.issue_term(found.issue)

    def _debate_issue(self, target: Target, debate) -> IssueTerm:
        """``issue_term`` for a debate (core/dc/debate.py): the term compiled
        from the debate's scope and moves - as recorded so far, while it is
        being recorded - and type-checked by replaying it whole.  A debate
        has no shared form."""
        from core.dc.unfold import UnfoldError
        s = self.session
        if self._registered_debate(debate):
            # its record: the term it was registered with, checked then
            return IssueTerm(target, None, debate, debate.issue, debate.given_term, None)
        refusal = self._logic_refusal()
        if refusal:
            raise LogicRefused(refusal, stage="graph")
        if not debate.moves:
            raise Refused(f"debate '{debate.name}' has no move yet.", stage="graph")
        if _pipeline_logger.isEnabledFor(logging.DEBUG):
            _pipeline_logger.debug("issue: debate '%s' is about %s[%s]; %s scope, %d move(s)%s",
                                   debate.name, debate.issue_prop, debate.issue[1][0], debate.scope,
                                   len(debate.moves), "" if debate.finished else ", still being recorded")
            artifact(_pipeline_logger, "issue: the debate '%s' was registered with (before unfolding)"
                     % debate.name, "\n".join([debate.header()] + [str(m) for m in debate.moves]))
        try:
            term = s.debate_term(debate)
        except UnfoldError as e:
            logger.warning("Unfolding refused for debate '%s': %s", debate.name, e)
            raise UnfoldRefused(str(e), stage="graph", cause=e)
        if s.typecheck_enabled:
            from core.dc.typecheck import typecheck, TypeCheckFailed
            try:
                typecheck(s, term, debate.name, debate.issue_prop, debate.onus == "con")
            except TypeCheckFailed as e:
                logger.warning("Type check failed for debate '%s': %s", debate.name, e)
                raise TypeCheckRefused(str(e), stage="graph", cause=e)
        return IssueTerm(target, None, debate, debate.issue, term, None)

    # -- graphs and labels ---------------------------------------------------

    def _remember_strict_edges(self, graph, issue_name: str) -> None:
        """Keep the strict edges an issue graph showed, by name, so `adopt`
        can promote one the user has seen.  Scoped to the document."""
        seen = self.session.doc.strict_edges
        for edge in graph.edges:
            if edge.strict and edge.name.endswith("*") and getattr(edge, "term", None) is not None:
                seen[edge.name] = (issue_name, edge, graph.nodes.get(edge.target_key, edge.target_key))

    @staticmethod
    def _report_onus_conflicts(graph) -> None:
        """Warn about propositions presumed on BOTH sides: both delegate the
        burden of refutation, so neither holds it (aida-onus-delegation-polarity)."""
        from core.comp.adf_label import opposing_presumptions
        clash = opposing_presumptions(graph)
        if clash:
            names = ", ".join(graph.nodes.get(key, key) for key in clash)
            logger.warning("Opposing presumptions on %s: both sides delegate the onus "
                           "of refutation, so neither side holds it.", names)

    @_operation
    def graph(self, target, *, whole: bool = False, labels: bool = False,
              semantics: str = "grounded", mode: str = "skeptical") -> GraphResult:
        """The debate graph of ``target``: the issue's, compiled from the
        shared debate (one instance of a sub-debate at a time) or from the
        unfolded term; ``document``: the document graph itself; with
        ``whole``, a debate's whole scope.  ``labels`` adds a labelling of
        ``semantics`` as an overlay (None, with the reason, if adf-bdd is
        missing or the semantics has no labelling), chosen as `evaluate`
        chooses its witness: skeptical, the statement-wise intersection of
        the labellings; credulous, the first that accepts the issue (else
        the grounded one).  ``labelling`` says which it is."""
        if semantics not in SEMANTICS or mode not in MODES:
            raise InvalidRequest(f"graph: semantics {SEMANTICS}, mode {MODES}")
        from core.dc.instances import IssueResolver
        from core.dc.strict import compile_issue, document_issue_graph, issue_strict_edges
        from core.comp.evaluate import _shared_issue_graph
        s = self.session
        target = self._as_target(target)
        name = target.text
        extension = self._extension(target)
        if extension is not None:
            return self._in_session(extension).graph(name, whole=whole, labels=labels,
                                                     semantics=semantics, mode=mode)
        issue = None                               # the statement a credulous overlay accepts
        if whole:
            if target.kind != "debate":
                raise InvalidRequest(f"graph: 'all' is for debates; '{name}' is not one.")
            debate = s.debates[name]
            scope = (debate.debate_session.session.graph if self._registered_debate(debate)
                     else s.debate_graph(debate))
            result = GraphResult(target, None, debate, scope, whole=True)
        elif self._registered(target) is not None:
            debate = self._registered(target)
            issue = debate.issue
            self._remember_strict_edges(debate.record_graph, name)
            result = GraphResult(target, None, debate, debate.record_graph, debate.given_term)
        elif target.kind == "document":
            self._report_onus_conflicts(s.graph)
            result = GraphResult(target, None, None, s.graph)
        else:
            found = self.issue_term(target, want_term=s.pipeline_unfolded)
            term, shared, issue = found.term, found.shared, found.issue
            if s.pipeline_unfolded:
                shared = None                      # `pipeline unfolded`: the reference path
            options = dict(strict_names=s.declarations.keys(),
                           strict_kinds=declaration_kinds(s.declarations))
            source = self._issue_source(found)
            try:
                graph = None
                if shared is not None and source is not None:
                    try:
                        graph = _shared_issue_graph(IssueResolver(shared, options["strict_names"],
                                                                  options["strict_kinds"]), name, source)
                    except (DebateCompileError, FirstOrderNotSupported, RecursionError):
                        raise                      # the unfolded term is deeper still
                    except Exception as e:
                        # The instance-wise compiler is checked against the
                        # unfolded term on every fixture; should it ever fail,
                        # say so and use the reference rather than refuse a
                        # sound debate.
                        logger.warning("Compiling '%s' from its shared debate failed (%s: %s); "
                                       "compiling the unfolded term instead.", name, type(e).__name__, e)
                        term = term if term is not None else self._unfolded(found)
                if graph is None and source is not None:
                    graph = document_issue_graph(
                        source, found.issue, issue_strict_edges(term, name, options["strict_names"]), name)
                if graph is None:
                    if term is None:                # not expected: a shared form always has a source
                        term = self._unfolded(found)
                    graph = compile_issue(term, name, **options)
            except (DebateCompileError, FirstOrderNotSupported) as e:
                logger.warning("Debate graph compilation refused for '%s': %s", name, e)
                raise CompileRefused(str(e), stage="graph", cause=e)
            except RecursionError as e:
                # tasks.org, aida-deep-term-recursion: the term walks recurse.
                logger.warning("Debate graph compilation refused for '%s': recursion depth exceeded.", name)
                raise TooDeep(f"the debate about '{name}' is nested too deeply for the compiler, "
                              f"which follows a chain of sub-debates by recursion.", stage="graph", cause=e)
            self._report_onus_conflicts(graph)
            self._remember_strict_edges(graph, name)
            result = GraphResult(target, found.argument, found.debate, graph, term)
        if result.debate is not None:
            result.order = {a: k for k, a in enumerate(result.debate.arguments, 1)}
            result.order_source = "debate"
        else:
            result.order = {a: k for k, a in enumerate(s.arguments, 1)}
        focus = issue if issue is not None else getattr(result.debate, "issue", None)
        if focus is not None and focus[0] in result.graph.nodes:
            result.root = focus[0]
        if labels:
            if mode == "credulous" and semantics != "grounded" and issue is None:
                raise InvalidRequest("graph: credulous needs an issue to accept; "
                                     f"'{name}' has none here (use skeptical).")
            try:
                result.labels, result.labelling = self._overlay(result.graph, semantics, mode, issue)
                if result.labels is None:
                    result.labels_unavailable = result.labelling
            except (AdfBddNotFound, AdfBddTimeout) as e:
                # The graph needs no labeller; labels are an overlay.  But
                # say loudly why they are missing - there is no fallback.
                logger.warning("Labels unavailable for the graph view: %s", e)
                result.labels_unavailable = str(e)
        return result

    @staticmethod
    def _overlay(graph, semantics: str, mode: str, issue):
        """The labelling drawn over a graph, and its description."""
        from core.comp.adf_label import grounded_labels, intersection_labelling, labellings
        if semantics == "grounded":
            return grounded_labels(graph), "grounded labelling"
        found = labellings(graph, semantics)
        if not found:
            return None, f"no {semantics} labelling exists"
        if mode == "skeptical":
            if len(found) == 1:
                return found[0], f"{semantics}, skeptical: its only labelling"
            return (intersection_labelling(found),
                    f"{semantics}, skeptical: the statement-wise intersection of its "
                    f"{len(found)} labellings (UNDEC where they differ)")
        for number, labels in enumerate(found, 1):
            if labels.get(issue) == "IN":
                return labels, (f"{semantics}, credulous: labelling {number} of {len(found)}, "
                                f"the first that accepts the issue")
        return (grounded_labels(graph),
                f"grounded labelling: no {semantics} labelling accepts the issue (credulous fallback)")

    @_operation
    def label(self, target, semantics: str = "grounded") -> LabelResult:
        """The ADF labellings of ``target``'s debate graph: the one grounded
        labelling, or every labelling of the semantics."""
        from core.comp.adf_label import labellings
        if semantics not in SEMANTICS:
            raise InvalidRequest(f"unknown semantics '{semantics}' (one of {', '.join(SEMANTICS)})")
        target = self._as_target(target)
        graph = self.graph(target).graph
        try:
            found = labellings(graph, semantics)
        except AdfBddNotFound as e:
            logger.error("Labelling refused for '%s': %s", target.text, e)
            raise LabellerMissing(str(e), stage="label", cause=e)
        except AdfBddTimeout as e:
            logger.error("Labelling refused for '%s': %s", target.text, e)
            raise LabellerTimeout(str(e), stage="label", cause=e)
        return LabelResult(target, graph, semantics, found)

    # -- evaluation ----------------------------------------------------------

    def _remember_evaluation(self, holder, nf) -> None:
        """Cache an evaluated normal form on its argument or debate, with the
        revision it belongs to (an issue has nothing to cache it on)."""
        if holder is not None:
            holder.labelled_nf = nf
            holder.labelled_nf_revision = self.session.revision

    @_operation
    def evaluate(self, target, *, mode: str = "skeptical", semantics: str = "preferred",
                 base: str = "cbn", witness=None, favour: bool = False, force=None):
        """Label-guided evaluation of ``target``'s debate term (an
        ``Evaluation``; a ``WitnessEvaluations`` for ``witness="all"``).

        The mode ranges over the semantics; the base strategy resolves only
        the critical pairs the witness labelling leaves open.  In credulous
        mode ``witness`` N picks labelling N of `label`, ``"all"`` evaluates
        under every labelling that accepts the issue; ``favour`` (credulous,
        an argument) prefers a witness in which the argument's own
        derivation is IN.  ``force`` (None: the session's `force` setting)
        commits every scaffold to one wing; off, a scaffold with more than
        one IN supporter or attacker stays undecided.  The normal form is
        cached on the argument or debate (`render NAME evaluated`)."""
        from core.comp.evaluate import (evaluate_debate, evaluate_witnesses, evaluate_shared,
                                        evaluate_witnesses_shared, EvaluationRefused)
        from core.dc.unfold import argument_edge
        s = self.session
        if mode not in MODES or semantics not in SEMANTICS or base not in BASES:
            raise InvalidRequest(f"evaluate: mode {MODES}, semantics {SEMANTICS}, base {BASES}")
        if witness is not None and mode != "credulous":
            raise InvalidRequest("evaluate: a witness number or 'all' requires credulous mode")
        target = self._as_target(target)
        name = target.text
        if target.kind == "document":
            raise InvalidRequest("evaluate needs an argument or debate name; 'document' has no issue.")
        extension = self._extension(target)
        if extension is not None:
            return self._in_session(extension).evaluate(name, mode=mode, semantics=semantics,
                                                        base=base, witness=witness, favour=favour)
        registered = self._registered(target)
        if registered is not None:
            return self._evaluate_registered(registered, target, mode, semantics, base, witness, favour)
        found = self.issue_term(target, want_term=s.pipeline_unfolded)
        arg, issue, term, shared = found.argument, found.issue, found.term, found.shared
        holder = arg if arg is not None else found.debate
        in_debate = found.debate if arg is not None else None     # the debate being recorded

        def remember(nf):
            """Cache the normal form; one evaluated in a debate's context
            stays with that debate, not with the argument."""
            if in_debate is not None:
                in_debate.argument_nfs[arg.name] = (self._debate_key(in_debate), nf)
            else:
                self._remember_evaluation(holder, nf)

        if s.pipeline_unfolded:
            shared = None                      # `pipeline unfolded`: the reference path
        favoured = None
        if favour:
            favoured = (argument_edge(self._issue_source(found) or s.graph, arg.name)
                        if arg is not None else None)
            if mode != "credulous" or witness is not None or favoured is None:
                raise InvalidRequest("'favour' needs credulous mode without a witness number and "
                                     "an argument with its own edge in the document.",
                                     stage="evaluate")
        common = dict(strict_names=s.declarations.keys(),
                      strict_kinds=declaration_kinds(s.declarations),
                      base=base, semantics=semantics, source=self._issue_source(found),
                      undecided=s.undecided, force=s.force if force is None else bool(force))

        def run(on_shared, on_term, **options):
            """Evaluate from the shared debate, one instance of a sub-debate
            at a time (core/dc/instances.py); should that route ever fail
            other than by a refusal, say so and evaluate the unfolded term,
            the reference it is tested against."""
            nonlocal term
            if shared is not None:
                try:
                    return on_shared(shared, name, **options)
                except (EvaluationRefused, DebateCompileError, FirstOrderNotSupported,
                        AdfBddNotFound, AdfBddTimeout, RecursionError):
                    raise
                except Exception as e:
                    logger.warning("Evaluating '%s' from its shared debate failed (%s: %s); "
                                   "evaluating the unfolded term instead.", name, type(e).__name__, e)
            if term is None:
                term = self._unfolded(found)          # the shared route's reference
            return on_term(term, name, **options)

        try:
            if witness == "all":
                results, _ = run(evaluate_witnesses_shared, evaluate_witnesses, **common)
                for _number, nf, _cls, _sigma in results:
                    remember(nf)
                return WitnessEvaluations(target, semantics, base, list(results),
                                          context=in_debate.name if in_debate is not None else None)
            options = dict(mode=mode, witness=witness, **common)
            if favoured is not None:
                options["favour"] = favoured
            nf, nf_class, sigma, graph = run(evaluate_shared, evaluate_debate, **options)
            self._remember_strict_edges(graph, name)
        except AdfBddNotFound as e:
            logger.warning("Evaluation refused for '%s': %s", name, e)
            raise LabellerMissing(str(e), stage="evaluate", cause=e)
        except AdfBddTimeout as e:
            logger.warning("Evaluation refused for '%s': %s", name, e)
            raise LabellerTimeout(str(e), stage="evaluate", cause=e)
        except (EvaluationRefused, DebateCompileError, FirstOrderNotSupported) as e:
            logger.warning("Evaluation refused for '%s': %s", name, e)
            raise EvaluationFailed(str(e), stage="evaluate", cause=e)
        except RecursionError as e:
            # tasks.org, aida-deep-term-recursion: the term walks recurse.
            logger.warning("Evaluation refused for '%s': recursion depth exceeded.", name)
            raise TooDeep(f"the debate about '{name}' is nested too deeply for the evaluator, "
                          f"which follows a chain of sub-debates by recursion.", stage="evaluate", cause=e)
        remember(nf)
        return Evaluation(target, mode, semantics, base, witness, favour, nf, nf_class, sigma, graph,
                          context=in_debate.name if in_debate is not None else None)

    # -- terms ---------------------------------------------------------------

    @_operation
    def term(self, target, which: Optional[str] = None) -> TermResult:
        """One of ``target``'s terms: ``registered`` (the term Fellowship
        returned, text only), ``enriched`` (the parsed, annotated body),
        ``unfolded`` (the debate term unfolded for it - the default),
        ``normal`` (its plain normal form), ``evaluated`` (the normal form of
        its last evaluation, refused if the document changed since).  An
        issue has only its unfolded term; a debate its term and its
        evaluation."""
        s = self.session
        target = self._as_target(target)
        name = target.text
        if which is not None and which not in TERM_SELECTORS:
            raise InvalidRequest(f"unknown term '{which}' (one of {', '.join(TERM_SELECTORS)})")
        extension = self._extension(target)
        if extension is not None:
            return self._in_session(extension).term(name, which)
        if target.kind == "debate":
            debate = s.debates[name]
            if which == "evaluated":
                stale = (debate.labelled_nf_revision != s.revision
                         and not self._registered_debate(debate))
                if debate.labelled_nf is None or stale:
                    raise NotFound(f"Debate '{name}' has no evaluation at the document's current "
                                   f"revision; run `evaluate {name}` first.")
                return TermResult(target, which, "the normal form of the last evaluation",
                                  debate.labelled_nf, s.revision)
            if which not in (None, "unfolded"):
                raise InvalidRequest(f"A debate has only an unfolded and an evaluated term, not '{which}'.")
            found = self._debate_issue(target, debate)
            return TermResult(target, "unfolded", f"the term of debate '{name}'", found.term, s.revision)
        if target.kind == "issue":
            if which not in (None, "unfolded"):
                raise InvalidRequest(f"An issue has only an unfolded term, not '{which}'.")
            return TermResult(target, "unfolded", f"the canonical debate term of {name}",
                              s.issue_term(target.issue), s.revision)
        if target.kind == "document":
            raise InvalidRequest("'document' has no term; name an argument, a debate or an issue.")
        arg = s.get_argument(name)
        if not arg:
            raise NotFound(f"Argument '{name}' not found.")
        if not arg.executed:
            arg.execute()
        if which == "registered":
            return TermResult(target, which, "the term Fellowship returned", arg.proof_term, s.revision)
        if which == "enriched":
            return TermResult(target, which, "the enriched term", arg.body, s.revision)
        if which == "normal":
            if arg.normal_body is None:
                arg.normalize()
            return TermResult(target, which, "the normal form", arg.normal_body, s.revision)
        debate = self._debate_context(target)
        if debate is not None and which == "evaluated":
            found = debate.argument_nfs.get(name)
            if found is None or found[0] != self._debate_key(debate):
                raise NotFound(f"'{name}' has no evaluation in debate '{debate.name}' as it now "
                               f"stands; run `evaluate {name}` first.")
            return TermResult(target, which, f"the normal form of its last evaluation in debate "
                                             f"'{debate.name}'", found[1], s.revision)
        if which == "evaluated":
            if arg.labelled_nf is None or arg.labelled_nf_revision != s.revision:
                raise NotFound(f"'{name}' has no evaluation at the document's current revision; "
                               f"run `evaluate {name}` first.")
            return TermResult(target, which, "the normal form of the last evaluation",
                              arg.labelled_nf, s.revision)
        if debate is not None:
            found = self._context_issue(target, arg, debate)
            what = ("its own term (not in the debate's graph)" if found.own_term
                    else f"the debate term unfolded for '{name}' in debate '{debate.name}'")
            return TermResult(target, "unfolded", what, found.term, s.revision)
        term = s.unfolded_term(arg)
        if term is None:
            return TermResult(target, "unfolded",
                              f"the canonical term of '{name}''s issue ('{name}' has no edge of its own)",
                              s.issue_term(s.issue_of(arg)), s.revision)
        return TermResult(target, "unfolded", f"the debate term unfolded for '{name}'", term, s.revision)

    @_operation
    def unfold(self, target) -> TermResult:
        """The debate term of an argument, issue or debate, kept until the
        document changes; nothing is added to the document."""
        refusal = self._logic_refusal()
        if refusal:
            raise LogicRefused(refusal, stage="unfold")
        return self.term(target, "unfolded")

    @_operation
    def render(self, target, which: Optional[str] = None, style: Optional[str] = None) -> Rendering:
        """A term of ``target`` as text: the term notation (``style`` None) or
        a natural-language style (RENDER_STYLES).  Without ``which`` an
        argument renders its registered body; anything else its unfolded
        term."""
        from pres.gen import pres_str, pres_tree
        s = self.session
        target = self._as_target(target)
        if which is None and target.kind == "argument":
            arg = s.get_argument(target.text)
            if not arg:
                raise NotFound(f"Argument '{target.text}' not found.")
            if not arg.executed:
                arg.execute()
            text = (arg.render(normalized=False) if style is None
                    else render_term(arg.body, style, s.declarations, s.decorations))
            return Rendering(target, None, style, f"argument {arg.name}", text)
        if which == "shared":
            return self._render_shared(target, style)
        found = self.term(target, which or "unfolded")
        term = found.term
        if isinstance(term, str):
            text = term
        elif style is None:
            text = pres_str(term) + "\n" + pres_tree(term)
        else:
            declarations, decorations = self._vocabulary(target)
            text = render_term(term, style, declarations, decorations)
        return Rendering(target, found.which, style, found.description, text)

    def _render_shared(self, target, style: Optional[str]) -> Rendering:
        """``render TARGET [STYLE] shared``: the debate as named sub-debates
        (core/dc/share.py), each written once - the root's term, then every
        named sub-debate under a header with the open sites it rests on,
        citations pointing to them by name.  For an argument (its debate,
        biased towards it) or an issue; a debate's own scope has no shared
        form yet."""
        from core.dc.unfold import UnfoldError
        from pres.gen import pres_tree
        from pres.nl import pretty_natural
        s = self.session
        if target.kind == "argument":
            arg = s.get_argument(target.text)
            if arg is None:
                raise NotFound(f"Argument '{target.text}' not found.")
            debate = self._debate_context(target)
            if debate is not None:
                raise InvalidRequest(f"render ... shared: the shared form is the document's; in "
                                     f"debate '{debate.name}' it has none yet. Render the unfolded "
                                     f"term, or ask after `cedat tempus.`")
            if not arg.executed:
                arg.execute()
            issue, top = s.issue_of(arg), arg
        elif target.kind == "issue":
            issue, top = target.issue, None
        else:
            raise InvalidRequest("`render ... shared` takes an argument or an issue; a debate's "
                                 "own scope has no shared form yet.")
        if issue not in set(s.graph.statements()):
            raise Refused(f"'{target.text}' is not in the document graph; it has no debate to share.",
                          stage="debate")
        try:
            shared = s.shared_debate(issue, top)
            root, rows = shared.presented()
        except UnfoldError as e:
            raise UnfoldRefused(str(e), stage="debate", cause=e)
        if style is None:
            return Rendering(target, "shared", None, "the shared debate", shared.to_text(tree=True))
        if style.strip().lower() == "mirror":
            raise InvalidRequest("render ... shared mirror: the shared form has no mirror rendering "
                                 "yet; render the argument itself in the mirror syntax.")
        sem = render_semantics(style)
        context = {"declarations": s.declarations, "decorations": s.decorations}
        lines = [pretty_natural(root, sem, **context)]
        sites = getattr(sem, "shared_site_templates", {}) or {}
        for name, markers, body in rows:
            lines.append("")
            lines.append(sem.shared_header_template.replace("@name", name))
            for marker in markers:
                kind, prop, refuted = site_marker(marker)
                name_ = ("presumed" if kind == "!" else "owed") + ("_refutation" if refuted else "")
                template = sites.get(name_)
                if template:
                    shown = render_prop(prop.strip(), s.declarations, s.decorations,
                                        getattr(sem, "connective_templates", {}))
                    lines.append(sem.indentation + template.replace("@prop", shown))
            lines.extend(sem.indentation + line
                         for line in pretty_natural(body, sem, **context).splitlines())
        return Rendering(target, "shared", style, "the shared debate, sub-debates by name",
                         "\n".join(lines))

    @_operation
    def share(self, name: str) -> Shared:
        """The debate about an argument's issue as named sub-debates, biased
        towards the argument as its evaluation is: the root's term, then one
        `NAME[open sites] := term` line per sub-debate it cites
        (core/dc/share.py)."""
        from core.dc.unfold import UnfoldError
        s = self.session
        arg = s.get_argument(name)
        if arg is None:
            raise NotFound(f"debate: no argument '{name}'.")
        target = Target("argument", name)
        debate = self._debate_context(target)
        if debate is not None:
            raise Refused(f"`share {name}.` gives the document's shared form; in debate "
                          f"'{debate.name}' there is none yet. Ask after `cedat tempus.`",
                          stage="debate")
        if not arg.executed:
            arg.execute()
        issue = s.issue_of(arg)
        document = s.graph
        if issue not in set(document.statements()):
            raise Refused(f"'{name}' is not in the document graph; it has no debate to share.",
                          stage="debate")
        try:
            shared = s.shared_debate(issue, arg)
            text = shared.to_text()
        except UnfoldError as e:
            logger.warning("Sharing refused for '%s': %s", name, e)
            raise UnfoldRefused(str(e), stage="debate", cause=e)
        display = f"{document.nodes.get(issue[0], arg.conclusion)}[{issue[1][0]}]"
        return Shared(target, issue, display, text, shared.named())

    @_operation
    def tree(self, target, *, mode: str = "pt", nl_style: str = "argumentation",
             which: Optional[str] = None) -> Tree:
        """The acceptance tree of ``target`` as DOT, coloured by the grounded
        labels of its debate graph (uncoloured, with a warning, if the graph
        is refused or adf-bdd is missing).  Draws the argument's normal form,
        or the term ``which`` selects (a debate: its term)."""
        from core.comp.adf_label import grounded_labels
        from pres.tree import render_acceptance_tree_dot
        s = self.session
        target = self._as_target(target)
        name = target.text
        arg = s.get_argument(name) if target.kind == "argument" else None
        if target.kind == "argument" and arg is None:
            raise NotFound(f"Argument '{name}' not found.")
        if target.kind in ("debate", "issue") and which is None:
            which = "unfolded"              # no term of its own to normalise
        labels = refused = unavailable = None
        try:
            graph = self.graph(target).graph
        except NotFound:
            raise
        except AidaError as e:
            if target.kind != "argument":
                raise
            logger.warning("Tree for '%s' drawn without labels: debate graph refused.", name)
            graph, refused = None, e
        if graph is not None:
            try:
                labels = grounded_labels(graph)
            except (AdfBddNotFound, AdfBddTimeout) as e:
                logger.warning("Tree for '%s' drawn without labels: %s", name, e)
                unavailable = str(e)
        if which is not None:
            found = self.term(target, which)
            if isinstance(found.term, str):
                raise InvalidRequest("tree: the registered term is text only; choose another term.")
            drawn = found.term
        else:
            if arg.normal_body is None:
                arg.normalize()
            drawn = arg.normal_body
        declarations, decorations = self._vocabulary(target)
        try:
            dot = render_acceptance_tree_dot(
                drawn, verbose=False, label_mode="proof" if mode != "nl" else "nl",
                nl_style=nl_style, declarations=declarations, decorations=decorations,
                labels=labels)
        except Exception as e:
            logger.error("Failed to build acceptance tree for '%s': %s", name, e)
            raise Refused(f"Failed to build acceptance tree for '{name}': {e}", stage="tree", cause=e)
        return Tree(target, dot, labels is not None, refused, unavailable)
