"""One interpreter for AIDA documents (tasks.org, aida-command-syntax):
scripts, the REPL and the document check all run commands through it.

``Interpreter(session).execute(item)`` runs one unit of ``wrap.syntax`` - a
Command, a comment, or a command that did not parse - and returns an
``Outcome``: its span, its kind, a status, a message and the value the
service returned.  It prints nothing; the CLI renders outcomes, the
document check serialises them.

Statuses:
- ``ok``: done; ``value`` holds the result;
- ``refused``: the document refused it (a name clash, a failed replay, a
  move that does not fit, a syntax error) - a strict script stops;
- ``reported``: a query that the pipeline refused (``error``): shown, never
  stops a script;
- ``error``: Fellowship refused a command - a script stops unless told not
  to;
- ``fatal``: the prover connection broke;
- ``cli``: a command only the CLI runs (explain, the deprecated term-level
  commands, load, save); the CLI runs it, a document check skips it;
- ``comment`` and ``stop`` for comment lines and ``%stop``.

Arguments are recorded as blocks: ``argument N : (P).`` ... ``dixi.``, and
``prove N.`` ... ``qed.`` (or ``dixi.``).  In a script the block is
replayed when it closes.  With ``live`` (the REPL) every line is sent to
Fellowship as it comes, and ``show_ui`` gets Fellowship's reply - the open
goals - after each.

Every unit run is kept in ``transcript``; ``save "FILE".`` writes it back
as a script (``write_transcript``): the accepted commands, or with ``save
all`` every command, each failed one after a ``%`` line saying why.
"""

from __future__ import annotations

import contextlib
from dataclasses import dataclass, field
from typing import Any, Callable, List, Optional

from core.dc.cite import CitationError, citation_target, is_strict_citation
from core.dc.tactics import TacticRefused, parse_tactic
from core.dc.debate import DebateError
from wrap.prover import MachinePayloadError, ProverError, StepOutsideArgument
from wrap.service import AidaError, Service
from wrap.syntax import (PROJECTIONS, VERBS, Command, Span, SyntaxRefused, Unit, parse_units, split,
                         parse)

QUERIES = ("graph", "label", "evaluate", "render", "unfold", "share")
CLI_ONLY = ("explain", "expand", "projection", "load", "save")
FAILED = ("refused", "error", "fatal", "reported")

#: Keywords whose commands take three words or more (`attack ARG TARGET`,
#: `attacker ARG NAME`, `out INDEX ARG NAME`): a line of one or two words
#: headed by one of them can only be a move by an argument of that name.
_MOVE_ONLY_WHEN_SHORT = frozenset(VERBS + PROJECTIONS)


def _command_prop(conclusion: str) -> str:
    """A conclusion in Fellowship's command syntax, as the replay sends it
    (Argument.execute): a stored conclusion is in the printer's syntax
    (``P x``), which Fellowship's parser does not read.  What AIDA cannot
    parse (a conjunction) goes as written."""
    from core.ac.prop_render import prop_to_command
    try:
        return prop_to_command(conclusion)
    except Exception:
        return conclusion


@dataclass
class Outcome:
    span: Optional[Span]
    text: str
    kind: str
    status: str
    message: str = ""
    value: Any = None
    error: Optional[BaseException] = None
    command: Optional[Command] = None
    diagnostics: List[Any] = field(default_factory=list)


class Interpreter:
    def __init__(self, session, *, live: bool = False,
                 show_ui: Optional[Callable[[Any], None]] = None,
                 read_more: Optional[Callable[[], str]] = None):
        self.session = session
        self.service = Service.of(session)
        self.live = live
        self.show_ui = show_ui or (lambda state: None)
        self.read_more = read_more
        #: The argument block being recorded: its name, conclusion,
        #: instructions, whether it is anti, and (live) Fellowship's state.
        self.recording: Optional[dict] = None
        #: The `register debate` block being read: its name, issue, whether
        #: legacy, its own declarations and its term.
        self.registering: Optional[dict] = None
        #: The directory relative paths in commands are read from (the
        #: running script's); None: the working directory.
        self.base_dir: Optional[str] = None
        #: Every unit run, in order: its text as written back, why it
        #: failed (None if it did not), and whether the accepted transcript
        #: keeps it - not a line of a block that was refused or abandoned.
        self.transcript: List[dict] = []
        self._abandoned: Optional[dict] = None
        #: The claim stated last, for the hint when proof steps follow it
        #: as in Fellowship, where `theorem` opens the proof.
        self._stated: Optional[str] = None

    # -- running -------------------------------------------------------------

    def run(self, text: str):
        """Every unit of ``text``, executed in order, as outcomes."""
        for item in parse_units(text):
            yield self.execute(item)

    def execute(self, item) -> Outcome:
        settings = getattr(self.session, "settings", None)
        with settings() if settings is not None else contextlib.nullcontext():
            outcome = self._execute(item)
        if not (isinstance(item, Command) and item.kind == "save"):
            self._log(item, outcome)
        return outcome

    def _log(self, item, o: Outcome) -> None:
        if isinstance(item, SyntaxRefused):
            text = item.text + "."
        elif isinstance(item, Unit):
            text = {"narration": f"# {item.text}", "silent": f"% {item.text}",
                    "stop": "%stop"}.get(item.kind, item.text)
        else:
            text = item.text + "."
        failure = None
        if o.status in FAILED:
            message = (o.message or "").strip()
            failure = f"{o.status}:" + ("\n" if "\n" in message else " ") + message
        self.transcript.append({"text": text, "failure": failure, "kept": failure is None})
        if self._abandoned is not None:
            # the block, from its opening line to this one, did not survive
            for entry in self.transcript[self._abandoned["_transcript_from"]:]:
                entry["kept"] = False
            self._abandoned = None

    def write_transcript(self, path: str, *, every: bool = False) -> int:
        """Write the transcript to ``path`` as a script: the accepted
        commands, or with ``every`` all of them, each failed one after a
        ``%`` line saying why.  Returns the number of lines written."""
        lines = []
        for entry in self.transcript:
            if every:
                if entry["failure"]:
                    # why, as silent comments; Fellowship's reply line by line
                    lines.extend(f"% {line}".rstrip() for line in entry["failure"].splitlines())
                lines.append(entry["text"])
            elif entry["kept"]:
                lines.append(entry["text"])
        if self.recording is not None:
            lines.append(f"% '{self.recording['name']}' was still being recorded; "
                         f"end it with `dixi.` (or `qed.`).")
        if self.registering is not None:
            lines.append(f"% debate '{self.registering['name']}' was still being registered; "
                         f"end it with `cedat tempus.`")
        with open(path, "w", encoding="utf-8") as handle:
            handle.write("\n".join(lines) + "\n")
        return len(lines)

    def _named_move(self, item) -> Optional[Command]:
        """The move ``item`` is when an argument's name is also a keyword
        (an argument called `attacker`, `sub` or `attack`): while a debate
        is recorded, a line of at most two words headed by a keyword that
        needs three is a move by the argument of that name.  Decided here,
        not by the parser, because a script is parsed before the arguments
        it registers exist."""
        if isinstance(item, SyntaxRefused):
            text = getattr(item, "text", "") or ""
        elif isinstance(item, Command) and item.kind in ("projection", "move"):
            text = item.text
        else:
            return None
        words = text.split()
        if (not words or len(words) > 2 or words[0] not in _MOVE_ONLY_WHEN_SHORT
                or getattr(self.session, "recording_debate", None) is None
                or self.recording is not None or not self.service.movable(words[0])):
            return None
        return Command("move", text, item.span,
                       {"verb": None, "argument": words[0],
                        "target": words[1] if len(words) == 2 else None})

    def _execute(self, item) -> Outcome:
        item = self._named_move(item) or item
        if isinstance(item, SyntaxRefused):
            return Outcome(item.span, "", "syntax", "refused", str(item), error=item)
        if isinstance(item, Unit):
            if item.kind == "incomplete":
                return Outcome(item.span, item.text, "syntax", "refused",
                               f"`{item.text}` does not end with a '.'")
            if item.kind == "stop":
                return Outcome(item.span, item.text, "stop", "stop")
            return Outcome(item.span, item.text, item.kind, "comment", item.text)
        command: Command = item
        try:
            outcome = self._dispatch(command)
        except MachinePayloadError as e:
            outcome = Outcome(None, command.text, command.kind, "fatal", str(e), error=e)
        outcome.span = command.span
        outcome.text = command.text
        outcome.command = command
        return outcome

    # -- dispatch ------------------------------------------------------------

    def _dispatch(self, c: Command) -> Outcome:
        s, svc = self.session, self.service
        if c.kind == "new_document":
            if self.recording is not None:
                self._abandoned = self.recording
                self._drop_recording()
            if self.registering is not None:
                self._abandoned, self.registering = self.registering, None
            return self._service(c, svc.new_document, c["logic"], c["minimal"])
        if c.kind == "save":
            return Outcome(None, c.text, c.kind, "cli")
        if self.recording is not None:
            return self._in_block(c)
        if self.registering is not None:
            return self._in_debate_block(c)
        if c.kind == "register_debate":
            self.registering = {"name": c["name"], "issue": c["issue"], "legacy": c["legacy"],
                                "declarations": [], "term": None, "_opened_at": c.span,
                                "_transcript_from": len(self.transcript)}
            return Outcome(None, c.text, c.kind, "ok",
                           f"Registering debate '{c['name']}': its own declarations, "
                           f"`term \"…\".`, then `cedat tempus.`")
        if c.kind == "debate_term":
            return Outcome(None, c.text, c.kind, "refused",
                           "`term` gives the term of a debate being registered; open one with "
                           "`register debate NAME : ISSUE.`")
        if c.kind == "argument":
            return self._open(c)
        if c.kind == "refine":
            return self._reopen(c)
        if c.kind in ("dixi", "qed"):
            hint = (f" '{self._stated}' is only stated: `prove {self._stated}.` opens its proof."
                    if self._stated is not None else "")
            return Outcome(None, c.text, c.kind, "refused", "Not currently recording an argument." + hint)
        if c.kind == "statement":
            o = self._service(c, svc.state, c["keyword"], c["name"], c["conclusion"], anti=c["anti"])
            if o.status == "ok":
                self._stated = c["name"]
            return o
        if c.kind == "debate":
            return self._service(c, svc.start_debate, c["name"], c["issue"], c["onus"], c["scope"])
        if c.kind == "extend_debate":
            return self._service(c, svc.start_extension, c["name"], c["parent"])
        if c.kind == "import_debate":
            return self._service(c, svc.import_debate, c["name"], c["language"], c["source"],
                                 base_dir=self.base_dir)
        if c.kind == "close_debate":
            return self._service(c, svc.close_debate)
        if c.kind == "move":
            return self._service(c, svc.move, c["argument"], c["verb"], c["target"])
        if c.kind == "register":
            return self._service(c, svc.register, c["name"], c["conclusion"], c["proof_term"],
                                 strict=c["strict"])
        if c.kind == "hammer":
            return self._service(c, svc.hammer, c["issue"], c["reasoner"], c["presumables"])
        if c.kind == "decorate":
            return self._service(c, svc.decorate, c["name"], c["template"])
        if c.kind == "adopt":
            return self._service(c, svc.adopt, c["edge"], c["name"])
        if c.kind == "typecheck":
            return self._service(c, svc.set_typecheck, c["mode"])
        if c.kind == "pipeline":
            return self._service(c, svc.set_pipeline, c["mode"])
        if c.kind == "subarguments":
            return self._service(c, svc.set_subarguments, c["mode"])
        if c.kind == "undecided":
            return self._service(c, svc.set_undecided, c["mode"])
        if c.kind == "force":
            return self._service(c, svc.set_force, c["mode"])
        if c.kind in QUERIES:
            return self._query(c)
        if c.kind in CLI_ONLY:
            return Outcome(None, c.text, c.kind, "cli")
        # opaque: a debate move by name while a debate is recorded, or a
        # Fellowship command
        words = c.text.split()
        if (getattr(s, "recording_debate", None) is not None
                and svc.movable(words[0]) and len(words) <= 2):
            o = self._service(c, svc.move, words[0], None, words[1] if len(words) == 2 else None)
            o.kind = "move"
            return o
        if svc._recording_extension() is not None and c.get("word") in ("declare", "deny"):
            return self._service(c, svc.command, c.text + ".")    # the extension's own
        return self._fellowship(c)

    def _service(self, c: Command, method, *args, **kwargs) -> Outcome:
        try:
            result = method(*args, **kwargs)
        except AidaError as e:
            return Outcome(None, c.text, c.kind, "refused", str(e), error=e,
                           diagnostics=list(e.diagnostics))
        made = getattr(result, "value", None)
        if (c.kind in ("register", "statement", "adopt", "import_debate") and made is not None
                and c.span is not None):
            made.span = c.span                      # where it sits in the text
        return Outcome(None, c.text, c.kind, "ok", getattr(result, "message", ""), value=result,
                       diagnostics=list(getattr(result, "diagnostics", [])))

    def _query(self, c: Command) -> Outcome:
        svc = self.service
        try:
            if c.kind == "graph":
                result = svc.graph(svc.target(c["target"]), whole=c["whole"], labels=True,
                                   semantics=c["semantics"], mode=c["mode"])
            elif c.kind == "label":
                result = svc.label(svc.target(c["target"]), c["semantics"])
            elif c.kind == "evaluate":
                result = svc.evaluate(svc.target(c["target"]), mode=c["mode"], semantics=c["semantics"],
                                      base=c["base"], witness=c["witness"], favour=c["favour"],
                                      force=c.args.get("force"))
            elif c.kind == "render":
                target = svc.target(c["target"])
                if c["which"] == "shared":
                    result = svc.render(target, c["which"], c["style"])
                else:
                    result = svc.term(target, c["which"] or "unfolded")
            elif c.kind == "unfold":
                if c["what"] == "debate" and c["target"] not in self.session.debates:
                    raise AidaError(f"unfold debate: no debate '{c['target']}'.")
                result = svc.unfold(svc.target(c["target"]))
            else:                                        # share
                result = svc.share(c["name"])
        except AidaError as e:
            return Outcome(None, c.text, c.kind, "reported", str(e), error=e,
                           diagnostics=list(e.diagnostics))
        return Outcome(None, c.text, c.kind, "ok", value=result,
                       diagnostics=list(getattr(result, "diagnostics", [])))

    def _fellowship(self, c: Command, *, include_ui: bool = False) -> Outcome:
        s = self.session
        try:
            send = getattr(s, "send_top_level", s.send_command)
            state = send(c.text + ".", include_ui=self.live or include_ui,
                         allow_incomplete=self.live)
            if self.live:
                self.show_ui(state)
        except MachinePayloadError:
            raise
        except ProverError as e:
            message = (e.ui or str(e)) if self.live else str(e)
            if isinstance(e, StepOutsideArgument) and self._stated is not None:
                message = (f"'{self._stated}' is only stated: `prove {self._stated}.` opens its "
                           f"proof, and `qed.` ends it.\n" + message)
            return Outcome(None, c.text, "fellowship", "error", message, error=e)
        return Outcome(None, c.text, "fellowship", "ok", value=state)

    # -- argument blocks -----------------------------------------------------

    def _block_session(self):
        """Where an argument block goes: the document's session, or, while
        an extension is recorded, the extension's (as ``NAME__x``)."""
        return self.service._recording_extension()

    def _start_kernel_recording(self, parent, current):
        """Keep the proof on the recording; scripted refusals still belong to its closing line."""
        from core.ac import referents
        from core.ac.prop_render import prop_to_command
        from core.ac.syntax import SyntaxErrorInSource
        from core.dc.argument import Argument
        branch = parent.recording_session()
        if branch is None:
            return False
        current["_recording"] = branch
        current["_document"] = parent.doc
        arg = current["_argument"] = Argument(branch, current["name"], current["conclusion"],
                                               instructions=current["instructions"],
                                               is_anti=current["is_anti"], referents=current.get("referents"))
        verb = "antitheorem" if arg.is_anti else "theorem"
        try:
            conclusion = prop_to_command(arg.conclusion)
        except SyntaxErrorInSource as exc:
            current["_failure"] = exc
            if not self.live:
                return True
            conclusion = arg.conclusion
        try:
            state = branch.send_command(
                f"{verb} {arg.name} : {arg._referent_env()}({conclusion}).",
                include_ui=self.live)
            current["_state"] = state
            arg.referent_env = arg._ordered_env(referents.env_of(state))
            if self.live:
                parent.doc.head = False
                self.show_ui(state)
            for i, instr in enumerate(current["instructions"]):
                if not self.live and "_next_failure" in current:
                    current["_failure"] = current.pop("_next_failure")
                    break
                status, why = self._live_step(current, instr, record=False,
                                              history=current["instructions"][:i])
                if status == "refused":
                    err = current.pop("_step_error", None) or ProverError(why)
                    if not self.live and instr.strip().lower() == "next":
                        current["_next_failure"] = err
                    else:
                        raise err
        except MachinePayloadError:
            raise
        except ProverError as exc:
            if self.live:
                raise
            current["_failure"] = exc
        return True

    def _open(self, c: Command) -> Outcome:
        from wrap.prefix import local_name
        from wrap.registry import start_recording
        s = self.session
        name, conclusion, anti = c["name"], c["conclusion"], c["anti"]
        extension = self._block_session()
        if extension is not None:
            s, name = extension.debate_session.session, local_name(extension.name, name)
        try:
            start_recording(s, name, anti)
        except ProverError as e:
            return Outcome(None, c.text, c.kind, "refused", str(e), error=e)
        current = {"name": name, "conclusion": conclusion, "instructions": [], "is_anti": anti,
                   "referents": c.args.get("referents"),
                   "_opened_at": c.span, "_transcript_from": len(self.transcript),
                   "_session": s, "_short": c["name"] if extension is not None else None}
        kind = "counterargument" if anti else "argument"
        try:
            private = self._start_kernel_recording(s, current)
        except MachinePayloadError:
            raise
        except ProverError as e:
            from wrap.registry import abandon
            abandon(s, current)
            return Outcome(None, c.text, c.kind, "refused", str(e), error=e)
        if self.live and not private:
            opener = "antitheorem" if anti else "theorem"
            try:
                env = f"[{current['referents']}] " if current["referents"] else ""
                current["_state"] = s.send_command(
                    f"{opener} {name} : {env}({_command_prop(conclusion)}).", include_ui=True)
                self.show_ui(current["_state"])
            except MachinePayloadError:
                raise
            except ProverError as e:
                if s.names.get(name) == "recording":
                    s.names.pop(name)
                return Outcome(None, c.text, c.kind, "error", str(e), error=e)
        self.recording = current
        self._stated = None
        return Outcome(None, c.text, c.kind, "ok",
                       f"Started recording {kind} '{name}' with conclusion '{conclusion}'.")

    def _reopen(self, c: Command) -> Outcome:
        from wrap.registry import reopen, abandon
        s = self.session
        if self._block_session() is not None:
            return Outcome(None, c.text, c.kind, "refused",
                           "refining an argument while an extension is recorded is not supported; "
                           "close the extension with `cedat tempus.` first.")
        try:
            current = reopen(s, c["name"])
        except ProverError as e:
            return Outcome(None, c.text, c.kind, "refused", str(e), error=e)
        try:
            private = self._start_kernel_recording(s, current)
        except MachinePayloadError:
            raise
        except ProverError as e:
            from wrap.registry import abandon
            abandon(s, current)
            return Outcome(None, c.text, c.kind, "refused", str(e), error=e)
        if self.live and not private:
            opener = "antitheorem" if current["is_anti"] else "theorem"
            try:
                current["_state"] = s.send_command(
                    f"{opener} {c['name']} : ({_command_prop(current['conclusion'])}).", include_ui=True)
            except MachinePayloadError:
                raise
            except ProverError as e:
                abandon(s, current)
                return Outcome(None, c.text, c.kind, "refused", str(e), error=e)
            replayed = [self._live_step(current, instr, record=False)[0]
                        for instr in current["instructions"]]
            if "refused" in replayed:
                abandon(s, current)
                s.send_command("discard theorem.")
                return Outcome(None, c.text, c.kind, "refused",
                               f"'{c['name']}' could not be replayed to continue it.")
            self.show_ui(current.get("_state"))
        current["_opened_at"] = c.span
        current["_transcript_from"] = len(self.transcript)
        self.recording = current
        self._stated = None
        return Outcome(None, c.text, c.kind, "ok",
                       f"Refining '{c['name']}' : {current['conclusion']}; end with `qed.` or `dixi.`")

    def _in_block(self, c: Command) -> Outcome:
        if c.kind in ("dixi", "qed"):
            return self._close(c, demand_strict=c.kind == "qed")
        if c.kind in ("argument", "refine", "statement", "debate"):
            return Outcome(None, c.text, c.kind, "refused",
                           f"'{self.recording['name']}' is still being recorded; end it with "
                           f"`dixi.` (or `qed.`) first.")
        if " ".join(c.text.split()) == "discard theorem":
            return self._discard(c)
        if not self.live and self.recording.get("_recording") is not None:
            current = self.recording
            if "_next_failure" in current:
                current["_failure"] = current.pop("_next_failure")
            if "_failure" not in current:
                status, why = self._live_step(current, c.text, record=False)
                if status == "refused":
                    key = "_next_failure" if c.text.strip().lower() == "next" else "_failure"
                    current[key] = current.pop("_step_error", None) or ProverError(why)
        if not self.live:
            self.recording["instructions"].append(c.text)
            return Outcome(None, c.text, "instruction", "ok")
        status, message = self._live_step(self.recording, c.text)
        return Outcome(None, c.text, "instruction", status, message)

    # -- register debate blocks ------------------------------------------------

    def _in_debate_block(self, c: Command) -> Outcome:
        """A line of a `register debate` block: a declaration of the
        debate's own, its term, or `cedat tempus.`"""
        current = self.registering
        if c.kind == "close_debate":
            return self._register_debate(c)
        if c.kind == "debate_term":
            if current["term"] is not None:
                return Outcome(None, c.text, c.kind, "refused",
                               f"debate '{current['name']}' already has its term.")
            current["term"] = c["proof_term"]
            return Outcome(None, c.text, c.kind, "ok")
        if c.kind == "opaque" and c["word"] in ("declare", "deny"):
            current["declarations"].append(c.text + ".")
            return Outcome(None, c.text, "declaration", "ok")
        return Outcome(None, c.text, c.kind, "refused",
                       f"debate '{current['name']}' is being registered: only its own "
                       f"`declare`/`deny`, `term \"…\".` and `cedat tempus.` go here.")

    def _register_debate(self, c: Command) -> Outcome:
        current, self.registering = self.registering, None
        if current["term"] is None:
            self._abandoned = current
            return Outcome(None, c.text, c.kind, "refused",
                           f"debate '{current['name']}' has no term; give it with `term \"…\".`")
        try:
            done = self.service.register_debate(current["name"], current["issue"], current["term"],
                                                current["declarations"], legacy=current["legacy"])
        except AidaError as e:
            self._abandoned = current
            return Outcome(None, c.text, "register_debate", "refused", str(e), error=e,
                           diagnostics=list(e.diagnostics))
        debate = done.value
        opened = current.get("_opened_at")
        if opened is not None and c.span is not None:
            debate.span = Span(opened.line, opened.col, c.span.end_line, c.span.end_col)
        return Outcome(None, c.text, "register_debate", "ok", done.message, value=done,
                       diagnostics=list(done.diagnostics))

    def _close(self, c: Command, *, demand_strict: bool) -> Outcome:
        current, self.recording = self.recording, None
        s = current.get("_session", self.session)
        if self.live and current.get("_recording") is None:
            try:
                self.show_ui(s.send_command("discard theorem.", include_ui=True))
            except MachinePayloadError:
                raise
            except ProverError:
                pass
        try:
            done = Service.of(s).finish_recording(current, demand_strict=demand_strict)
        except AidaError as e:
            self._abandoned = current
            return Outcome(None, c.text, c.kind, "refused", str(e), error=e,
                           diagnostics=list(e.diagnostics))
        arg = done.value
        if current.get("_short") is not None:
            self.service.keep_in_extension(current["_short"], arg)
        opened = current.get("_opened_at")
        if opened is not None and c.span is not None:
            # where the argument sits in the text: its whole block
            arg.span = Span(opened.line, opened.col, c.span.end_line, c.span.end_col)
        message = (f"'{arg.name}' proved: {arg.conclusion}." if demand_strict else
                   f"Argument '{arg.name}' executed and registered with conclusion '{arg.conclusion}'.")
        return Outcome(None, c.text, c.kind, "ok", message, value=arg, diagnostics=list(done.diagnostics))

    def _discard(self, c: Command) -> Outcome:
        """`discard theorem.` in a block abandons the recording, as it
        abandons a proof in Fellowship: nothing is registered, and the name
        goes back to what it was (a refinement leaves the argument as it
        was before `refine`)."""
        from wrap.registry import abandon
        current = self.recording
        self._abandoned = current
        self._drop_recording()
        abandon(current.get("_session", self.session), current)
        return Outcome(None, c.text, c.kind, "ok",
                       f"Discarded the recording of '{current['name']}'; nothing registered.")

    def _drop_recording(self) -> None:
        current, self.recording = self.recording, None
        if self.live and current.get("_recording") is None:
            try:
                current.get("_session", self.session).send_command("discard theorem.")
            except ProverError:
                pass

    def _live_step(self, current: dict, command: str, *, record: bool = True, history=None) -> tuple[str, str]:
        """Run one recorded line live: ("ok", "") or ("refused", why) - why
        is Fellowship's reply when it refused (MachinePayloadError
        propagates).  `cite NAME` uses a registered argument at the focused
        goal: a strict one Fellowship closes itself, a defeasible one leaves
        the site open and moves on.  A cited site is closed as far as the
        author is concerned, so no later step may land on it: the focus is
        moved off first, and a step with only cited sites left is refused."""
        from core.dc.argument import Argument, _is_elim
        recording = current.get("_recording")
        s = recording or current.get("_session", self.session)
        probe = current.get("_argument") or Argument(s, name=current["name"], conclusion=current["conclusion"])
        state = current.get("_state")
        cited_sites = current.setdefault("_cited_sites", set())
        saved = None
        if recording is not None:
            saved = (
                recording.backend.session.snapshot(),
                state,
                len(probe.citations),
                set(cited_sites),
            )

        def rollback():
            if saved is not None:
                recording.backend.session, current["_state"], cit_len, prev_sites = saved
                del probe.citations[cit_len:]
                cited_sites.clear()
                cited_sites.update(prev_sites)

        def metas(st):
            return Argument._goal_metas(probe, st)

        try:
            cited = citation_target(s, command)
            if cited is not None:
                site, side, prop = probe._cite_site(state, cited, command)
                strict = is_strict_citation(s, cited.name)
                if strict:
                    output = s.send_command(f"{'axiom' if side == 'rhs' else 'moxia'} {cited.name}.",
                                            include_ui=self.live)
                else:
                    cited_sites.add(site)
                    output = state
                    if len(metas(state)) > 1:
                        output = s.send_command("next.", include_ui=self.live)
                if current.get("_argument") is not None:
                    probe.citations.append((site, cited.name, strict, prop))
                self.show_ui(output)
            else:
                if cited_sites:
                    for _ in range(len(metas(state)) + 1):
                        focused = probe._focused_goal(state)
                        if focused is None or focused[0] not in cited_sites:
                            break
                        if set(metas(state)) <= cited_sites:
                            if self.live:
                                rollback()
                                return "refused", "every open goal is a cited site; no step can land on one"
                            from wrap.prover import CitationRefused
                            raise CitationRefused(f"`{command}` would work on the cited goal {focused[0]}, "
                                                  "and no other goal is open; a cited goal is closed by "
                                                  "`cite`, so the argument is complete here.")
                        state = s.send_command("next.", include_ui=self.live)
                        current["_state"] = state
                if parse_tactic(command) is not None:
                    output = probe.run_tactic(
                        state, command, send=lambda c: s.send_command(c, include_ui=self.live))
                    self.show_ui(output)
                    if isinstance(output, dict):
                        current["_state"] = output
                    if record:
                        current["instructions"].append(command)
                    return "ok", ""
                instr_history = current["instructions"] if history is None else history
                if _is_elim(command) and probe._uses_derived(instr_history):
                    probe.refuse_elim_on_derived(state, command, instr_history)
                output = s.send_command(command + ".", include_ui=self.live, allow_incomplete=True)
                self.show_ui(output)
                while isinstance(output, dict) and output.get("_need_more_input") and self.read_more:
                    output = s.send_command(self.read_more(), include_ui=self.live, allow_incomplete=True)
                    self.show_ui(output)
                if isinstance(output, dict) and output.get("_need_more_input"):
                    rollback()
                    return "refused", "the command is incomplete: Fellowship is still waiting for its end"
        except MachinePayloadError:
            raise
        except ProverError as e:
            rollback()
            if not self.live:
                current["_step_error"] = e
            return "refused", e.ui or str(e)
        except (CitationError, TacticRefused) as e:
            rollback()
            if not self.live:
                from wrap.prover import CitationRefused, RuleRefused
                current["_step_error"] = (CitationRefused(str(e)) if isinstance(e, CitationError)
                                          else RuleRefused(f"`{command}`: {e}"))
            return "refused", str(e)
        if isinstance(output, dict):
            current["_state"] = output
        if record:
            current["instructions"].append(command)
        return "ok", ""
