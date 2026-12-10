import contextlib, os, re, logging, threading, warnings
from typing import Any, List, Tuple, Optional, Dict
from core.ac.signature import Declaration
# The process, its transport and its payloads are the backend's
# (wrap/backends/fellowship.py); the names below stay importable from here.
from wrap.backends.base import MachinePayloadError, ProverError
from wrap.backends.fellowship import (  # noqa: F401  (REPLY_END, human_reply: re-exported)
    MACHINE_BLOCK_RE, REPLY_END, FellowshipBackend, IncompleteReply, human_reply,
)
from wrap.document import Document
from wrap import kernel_env
from wrap.prefix import SEPARATOR, prefix
from core.dc.debate_graph import (
    DebateGraph, DebateCompileError, compile_debate, declaration_kinds, canonical_prop,
    SYNTHETIC_PREFIX,
)
from core.dc.share import ANON_PREFIX, SharedDebate, share
from core.ac.ast import FirstOrderNotSupported
from core.ac.derived import elaborate_command, has_derived, written_propositions
from core.ac.prop import Prop, PropError

logger = logging.getLogger('fsp.wrapper')

class NameClash(ProverError):
    """A name is already taken in this document (tasks.org,
    aida-statements-and-witnesses).  Refused before the prover sees it."""


class CitationRefused(ProverError):
    """`axiom NAME` cited a registered argument that does not fit the goal:
    the wrong side or the wrong proposition."""


class RuleRefused(ProverError):
    """A step that decomposes a derived connective the user wrote (``~A``)
    by another rule than its tactic (``elim`` instead of ``tactic neg``),
    or a ``tactic`` step that cannot run at the focused goal (tasks.org,
    aida-derived-negation; core/dc/tactics.py)."""


class StepOutsideArgument(ProverError):
    """A proof step (a tactic, ``next``, ``qed``, ``discard theorem``)
    given outside an argument, where Fellowship has no theorem open: it
    answers with a note only, and the wrapper refuses the step."""


#: Fellowship's notes for a step with no theorem open (tactics.ml,
#: ``Goal_exists false``; instructions.ml, ``What_qed``).
_NO_GOAL_NOTES = {"Where is the goal ?", "Quid erat demonstrandum?"}


class ReferentRefused(ProverError):
    """An argument has a discourse referent its conclusion does not state:
    deferred by design, not refused by the logic (tasks.org,
    aida-discourse-referents)."""


class StrictnessRefused(ProverError):
    """`qed` demanded a strict witness and the witness still has open
    obligations or presumptions.  Nothing reaches Fellowship's theorems."""


class GraphRefused(ProverError):
    """The argument cannot be compiled into the document graph, so it is
    not registered.  Registering it anyway would leave an argument the
    term-level commands know and the labelling never sees."""


#: Prefixes of the names the wrapper generates itself: the ones it sends to
#: Fellowship (the type oracle's replay, the theta-expansion names) and the
#: ones it gives to sub-debates nobody named (core/dc/share.py).  A user name
#: with one of them could collide with a generated one, so it is refused.
RESERVED_PREFIXES = ("typecheck_", SYNTHETIC_PREFIX, ANON_PREFIX)

#: What may refine what: a recording becomes the argument it records, a
#: statement's enthymeme becomes its witness.  Anything else is a clash.
_REFINABLE = {"recording", "statement"}

#: Fellowship's logic toggles: valid only before a document's first
#: instruction.
LOGIC_TOGGLES = ("lk", "lj", "minimal", "full")
_LOGIC_REPLY = re.compile(r"Current logic:\s*(minimal\s+)?\s*(intuitionistic|classic)")
_TOO_LATE = "Only the first instructions can be used to specify a logical setting"


def _env_flag(name: str, default: str, true_values=("1", "true", "yes", "on")) -> bool:
    return os.getenv(name, default).strip().lower() in true_values

class ProverWrapper:
    """
    The session: the argumentation layer on top of the prover.  Its backend
    (wrap/backends/, ``self.backend``) executes the prover's commands; the
    session sends them (send_command), applies what a reply means, and holds
    the document - declarations, arguments, debates (self.doc) - and the
    parsed last reply (self.last_state).

TODO: Unified exception handling and logging.
TODO: Consistent use of type annotations.
TODO: Mechanism to declare a scenario of default assumptions.
    """
    def __init__(self, prover_cmd, env: Optional[dict] = None, log_level: Optional[int] = None,
                 backend: Any = None, *, backend_mode: Optional[str] = None,
                 parser: Optional[str] = None, typecheck_route: Optional[str] = None):
        if log_level is not None:
            logger.setLevel(log_level)

        env_used = (env or os.environ).copy()
        env_used.setdefault("FSP_MACHINE", "1")
        #: How this Fellowship was started: a debate session starts its own
        #: the same way (``spawn_child``).
        self.prover_cmd, self.env = prover_cmd, env_used

        #: The session's switches (kernel/PLAN.md 4.4, plan item 34 d), fixed for its life: who
        #: executes its commands (``fellowship``, ``kernel``, ``shadow``), who reads the
        #: wrapper's syntax (``lark``, ``kernel``, ``shadow``) and how a debate term is
        #: type-checked (``replay``, ``direct``, ``shadow``).  Given, or the environment
        #: variables ACDC_BACKEND, ACDC_PARSER, ACDC_TYPECHECK_ROUTE, or the defaults.
        self.backend_mode = kernel_env.setting("backend", backend_mode)
        self.parser_route = kernel_env.setting("parser", parser, backend=self.backend_mode)
        self.typecheck_route = kernel_env.setting("typecheck_route", typecheck_route,
                                                  backend=self.backend_mode)
        #: What executes the commands (wrap/backends/): the Fellowship process; under the
        #: kernel backend the kernel's proof-state engine, in process; under shadow
        #: Fellowship, with the kernel's answers compared (wrap/backends/kernel.py).
        self.backend = (backend if backend is not None
                        else self._backend_for(prover_cmd, env_used, mode=self.backend_mode))
        if hasattr(self.backend, "kernel") and hasattr(self.backend.kernel, "kernel"):
            self._kernel = self.backend.kernel.kernel          # shadow: the kernel backend's
        elif hasattr(self.backend, "session"):
            self._kernel = self.backend.kernel
        self.last_state: Any = None
        #: One Fellowship process answers one command at a time.  Every send
        #: holds the lock; a compound operation (a replay, a new document, a
        #: service call) holds it around all its sends - it is re-entrant.
        self.lock = threading.RLock()
        # Session settings: read from the environment once, here, and kept
        # across documents.
        self.echo_notes = os.getenv("FSP_ECHO_NOTES", "1").lower() not in {"0", "false", "no"}
        # Whether `graph ... show` and `tree` may write image/DOT files and open
        # a viewer.  ACDC_NO_RENDER=1 turns both off for a whole session (test
        # runs, headless CI); ACDC_NO_OPEN is the narrower "write but do not
        # open".  execute_script can override it per script.
        self.render_files = os.getenv("ACDC_NO_RENDER", "").lower() in {"", "0", "false", "no"}
        #: Whether unfolded terms are replayed through Fellowship before use
        #: (default on; FSP_TYPECHECK=0 or `typecheck off` disables).
        self.typecheck_enabled = os.getenv("FSP_TYPECHECK", "1") != "0"
        #: Whether the type check replays the whole unfolded term instead of
        #: one definition at a time (FSP_TYPECHECK=expanded or `typecheck
        #: expanded`).  The expanded replay is the older, exponentially larger
        #: check, kept as the reference the per-definition check is tested
        #: against (core/dc/typecheck.py).
        self.typecheck_expanded = os.getenv("FSP_TYPECHECK", "1") == "expanded"
        #: Whether graph, label and evaluate work on the term unfolded from
        #: the document graph instead of on the shared debate.  Off by
        #: default again since the shared route builds the stacked shape and
        #: the argument entrypoints (aida-shared-route-stack-shape).
        #: FSP_PIPELINE=unfolded or `pipeline unfolded` selects the unfolded route.
        self.pipeline_unfolded = os.getenv("FSP_PIPELINE", "shared") == "unfolded"
        #: At an exposed node whose statement is already bound: "default"
        #: keeps the node's own derivation iff its argument has primacy,
        #: "share" never, "preserve" always (core/dc/unfold.py,
        #: ``Unfolder``; tasks.org, aida-circular-support-design).
        #: FSP_SUBARGUMENTS or `subarguments MODE` selects it.
        self.subarguments = os.getenv("FSP_SUBARGUMENTS", "default")
        #: What credulous evaluation does where its witness labelling leaves
        #: a scaffold UNDEC: "witness" resolves it as not accepted (as in
        #: skeptical mode), "credulous" uses the old tiebreak (keep the
        #: supporter, drop the attack) - core/comp/evaluate.py, UNDECIDED;
        #: tasks.org, aida-credulous-tiebreak-grounded.  FSP_UNDECIDED or
        #: `undecided MODE` selects it.
        self.undecided = os.getenv("FSP_UNDECIDED", "witness")
        #: Whether evaluation commits every scaffold to one wing (on, the
        #: default and the behaviour before 2026-11-27) or leaves a scaffold
        #: with more than one IN supporter or attacker undecided (off):
        #: tasks.org, aida-evaluation-answer-selection.  FSP_FORCE or
        #: `force on|off` selects it.
        self.force = os.getenv("FSP_FORCE", "on") != "off"
        #: The current document (wrap/document.py).  Fellowship starts in a
        #: fresh theory; ``new_document`` sets its logic (setup_prover).
        self.doc = Document()

    @contextlib.contextmanager
    def settings(self):
        """The session's switches in force for the work done inside (kernel/PLAN.md 4.4, plan
        item 34 d): the parser, which code without a session at hand reads through
        ``core.ac.syntax.ROUTE``.  The backend and the type-check route are read off the session."""
        from core.ac import syntax
        token = syntax.ROUTE.set(self.parser_route)
        try:
            yield self
        finally:
            syntax.ROUTE.reset(token)

    @staticmethod
    def _backend_for(prover_cmd, env_used, *, like: Any = None, mode: Optional[str] = None):
        """The backend ``mode`` names (by default ACDC_BACKEND's); ``like``: the parent's, for a
        debate session."""
        mode = kernel_env.setting("backend", mode)
        if mode == "fellowship":
            return FellowshipBackend(prover_cmd, env_used)
        from wrap.backends.kernel import KernelBackend, ShadowBackend
        if mode == "kernel":
            return like.spawn() if like is not None else KernelBackend()
        fellowship = FellowshipBackend(prover_cmd, env_used)
        if like is not None:
            return like.spawn(fellowship)
        return ShadowBackend(fellowship, KernelBackend(with_decls=True))

    @property
    def prover(self):
        """The Fellowship process the backend speaks to (pexpect)."""
        return self.backend.process

    @property
    def lost(self) -> Optional[str]:
        """Why the backend gave its process up, or None (aida-prover-timeout-desync)."""
        return self.backend.lost

    # -- the document --------------------------------------------------------

    @property
    def arguments(self) -> Dict[str, Any]:
        return self.doc.arguments

    @property
    def declarations(self) -> Dict[str, Declaration]:
        return self.doc.declarations

    @property
    def decorations(self) -> Dict[str, str]:
        return self.doc.decorations

    def new_document(self, logic: str = "lk", minimal: bool = False) -> Document:
        """Start a new document: reset Fellowship (``discard all.``), set the
        logic - both flags, since Fellowship keeps them across the reset -
        and replace the document.  Session settings survive.  Raises
        ProverError if Fellowship does not confirm the logic."""
        with self.lock:
            old = self.doc
            if old.recording_debate is not None:
                logger.warning("Debate '%s' was still being recorded; the new document "
                               "discards it.", old.recording_debate)
            # The new document is installed first, at its head, so that the
            # toggles below pass the head check and set its logic.
            self.doc = Document(logic, minimal, revision=old.revision + 1)
            # Fellowship's own notes ("Prover reset.", "Current logic: ...")
            # would repeat what the caller reports once.
            echo, self.echo_notes = self.echo_notes, False
            try:
                self.send_command("discard all.")
                self.doc.head = True
                self.send_command("minimal." if minimal else "full.")
                self.send_command(f"{logic}.")
            finally:
                self.echo_notes = echo
            if (self.doc.logic, self.doc.minimal) != (logic, minimal):
                raise ProverError(
                    f"Fellowship did not switch to {Document(logic, minimal).logic_name}; "
                    f"it reports {self.doc.logic_name}.")
            self._close_debate_sessions(old)
            logger.debug("New document (%s).", self.doc.logic_name)
            return self.doc

    def recording_session(self):
        """A kernel recording has private engine and reply state and reads the document's names."""
        from copy import copy
        from wrap.backends.kernel import KernelBackend
        if not isinstance(self.backend, KernelBackend):
            return None
        branch = copy(self)
        branch.backend = copy(self.backend)
        branch.backend.session = self.backend.session.recording()
        branch.doc = copy(self.doc)
        branch.doc.declarations = self.declarations.copy()
        branch.doc.written = self.doc.written.copy()
        return branch

    def finish_recorded_proof(self, branch):
        """Check the assembled term against the current document before entering it."""
        from wrap.backends.kernel import BEGIN, END
        from wrap.audit.kernel import submit_from_engine
        with self.lock:
            payload = self.backend.session.finish_recording(branch.backend.session)
            submit_from_engine(self.backend.session)
            self._finalize_state_from_output(BEGIN + payload + END, command_for_error="qed.")
            self.doc.env = self.backend.session.env()
            kernel_env.derive(self)

    # -- debate sessions (wrap/debate_session.py) ----------------------------

    def spawn_child(self, *, env: Any = None, written: Optional[Dict[str, str]] = None,
                    order: Optional[List[str]] = None) -> "ProverWrapper":
        """A new session with its own Fellowship, started as this one was,
        holding a classical document (debates are classical) and this
        session's settings.  The caller owns it and closes it."""
        # one kernel for the session and its debate sessions: their environments share the
        # session's store (kernel/PLAN.md M6, M7)
        from wrap.backends.kernel import KernelBackend
        like = self.backend if hasattr(self.backend, "spawn") else None
        if env is not None and isinstance(like, KernelBackend):
            backend = like.spawn(env=env)
        else:
            backend = (self._backend_for(self.prover_cmd, self.env, like=like, mode=self.backend_mode)
                       if like is not None else None)
        child = ProverWrapper(self.prover_cmd, env=self.env, backend=backend,
                              backend_mode=self.backend_mode, parser=self.parser_route,
                              typecheck_route=self.typecheck_route)
        if getattr(self, "_kernel", None) is not None:
            child._kernel = self._kernel
        try:
            if env is not None and isinstance(like, KernelBackend):
                child.doc = Document(env.logic, env.minimal, revision=1)
                if written:
                    child.doc.written.update(written)
                child.doc.env = child.backend.session.env()
                kernel_env.derive(child, order)
                for name in child.declarations:
                    child.names[name] = "declaration"
                child.doc.head = not bool(child.declarations)
            else:
                child.new_document("lk")
        except BaseException:
            child.close()
            raise
        for setting in ("echo_notes", "render_files", "typecheck_enabled", "typecheck_expanded",
                        "pipeline_unfolded", "subarguments", "undecided"):
            setattr(child, setting, getattr(self, setting))
        return child

    @staticmethod
    def _close_debate_sessions(doc: Document) -> None:
        """Close the debate sessions a dropped document holds."""
        for debate_session in list(doc.debate_sessions):
            debate_session.close()

    @staticmethod
    def _unquote(atom: Any) -> Any:
        if isinstance(atom, str) and len(atom) >= 2 and atom[0] == '"' and atom[-1] == '"':
            return atom[1:-1]
        return atom

    def send_command(self, command: str, silent: int = 1, *, include_ui: bool = False, allow_incomplete: bool = False) -> Dict[str, Any]:
        """Send a single command to Fellowship.

        command -- The command string
        silent -- A flag determining verbosity (off if 1). TODO: Replace by dedicated logger.

        Returns a preparsed (sexp) proof state.

        A logic toggle (``lk.``, ``lj.``, ``minimal.``, ``full.``) is valid
        only at the head of a document: later it raises ProverError, as
        Fellowship would refuse it; at the head the document records the
        logic Fellowship reports.  Any other command ends the head.
        """
        word = command.strip().rstrip(".").strip()
        with self.lock:
            if word in LOGIC_TOGGLES:
                return self._toggle_logic(command, silent=silent, include_ui=include_ui)
            if not word.startswith("machine ") and word != "discard all":
                self.doc.head = False
            return self._send(command, silent=silent, include_ui=include_ui,
                              allow_incomplete=allow_incomplete)

    def _toggle_logic(self, command: str, *, silent: int = 1, include_ui: bool = False) -> Dict[str, Any]:
        word = command.strip().rstrip(".").strip()
        if not self.doc.head:
            # Past the head only a change is refused: asking for the logic
            # in force (a script's `lk.` loaded into a classical document)
            # is a no-op, and Fellowship is not asked.
            unchanged = {"lk": self.doc.logic == "lk", "lj": self.doc.logic == "lj",
                         "minimal": self.doc.minimal, "full": not self.doc.minimal}[word]
            if unchanged:
                logger.debug("'%s': the document is already %s; nothing to switch.",
                             command.strip(), self.doc.logic_name)
                return dict(self.last_state or {})
            raise ProverError(
                f"'{command.strip()}': the logic is chosen when a document starts "
                f"(`new document [minimal] lk|lj.`); this document is {self.doc.logic_name}.")
        state = self._send(command, silent=silent, include_ui=True)
        reply = state.get("_ui", "")
        if _TOO_LATE in reply:
            self.doc.head = False
            raise ProverError(f"'{command.strip()}': Fellowship refuses it - {_TOO_LATE.lower()}.")
        match = _LOGIC_REPLY.search(reply)
        if match is None:
            raise ProverError(f"'{command.strip()}': Fellowship did not report the logic: {reply!r}")
        self.doc.minimal = bool(match.group(1))
        self.doc.logic = "lj" if match.group(2) == "intuitionistic" else "lk"
        kernel_env.fresh_env(self)        # the logic is set at the head: an empty environment in it
        if not include_ui:
            state.pop("_ui", None)
        return state

    def _elaborated(self, command: str) -> str:
        """``command`` as Fellowship receives it: with the derived
        connectives elaborated (core/ac/derived.py).  Fellowship never sees
        one, so a command still holding one after elaboration is refused
        here rather than sent.  What a ``declare`` or ``theorem`` wrote is
        kept (``Document.written``), so the declaration Fellowship reports
        back elaborated is recorded as written."""
        elaborated = elaborate_command(command)
        if has_derived(elaborated):
            raise ProverError(
                f"'{command.strip()}': a derived connective could not be elaborated "
                f"(a proposition in it cannot be read); Fellowship never sees one.")
        if elaborated != command:
            self.doc.written.update(written_propositions(command))
        return elaborated

    def _as_written(self, name: str, reported: str) -> str:
        """The proposition Fellowship reports for ``name``, as the user
        wrote it where the two are the same statement."""
        written = self.doc.written.get(name)
        if written is None:
            return reported
        try:
            if canonical_prop(written) == canonical_prop(reported):
                return str(Prop.parse(written))
        except PropError:
            pass
        return reported

    def _send(self, command: str, silent: int = 1, *, include_ui: bool = False, allow_incomplete: bool = False) -> Dict[str, Any]:
        command = self._elaborated(command)
        pending = kernel_env.before(self, command)
        try:
            output = self.backend.request(command, allow_incomplete=allow_incomplete)
        except IncompleteReply as e:
            state: Dict[str, Any] = {"_need_more_input": True}
            if include_ui:
                state["_ui"] = MACHINE_BLOCK_RE.sub("", e.text).strip()
            return state
        try:
            state = self._finalize_state_from_output(
                output,
                command_for_error=command,
                silent=silent,
                include_ui=include_ui,
                allow_incomplete=allow_incomplete,
            )
        except ProverError as e:
            kernel_env.after(self, command, None, pending, error=e)
            raise
        self._attach_term_tree(state)
        kernel_env.after(self, command, state, pending)
        return state

    def _attach_term_tree(self, state) -> None:
        """``kernel``: the reply's term as the engine holds it, beside its printing (kernel/PLAN.md
        4.4, ``proof-term-tree``), so that no printed term is read on the path of a step."""
        tree = getattr(self.backend, "term_tree", None)
        if tree is not None and isinstance(state, dict) and "proof-term" in state:
            handle = tree()
            if handle is not None:
                state["proof-term-tree"] = handle

    def send_commands(self, commands: List[str], silent: int = 1, *, include_ui: bool = False) -> Dict[str, Any]:
        """Send a batch of complete Fellowship commands and return the final state.

        The commands are written to the prover in one block, then we consume one
        prompt per command.  Each prompt segment is finalized in order so errors
        from intermediate commands are surfaced just as they are with repeated
        :meth:`send_command` calls.
        """
        cleaned = [cmd.strip() for cmd in commands if cmd and cmd.strip()]
        if not cleaned:
            raise ValueError("send_commands requires at least one command")

        if any(c.rstrip(".").strip() in LOGIC_TOGGLES for c in cleaned):
            raise ProverError("a logic toggle cannot be batched; send it on its own")
        with self.lock:
            self.doc.head = False
            return self._send_batch(cleaned, silent=silent, include_ui=include_ui)

    def _send_batch(self, cleaned: List[str], *, silent: int = 1, include_ui: bool = False) -> Dict[str, Any]:
        cleaned = [self._elaborated(c) for c in cleaned]
        outputs = self.backend.request_batch(cleaned)
        state: Optional[Dict[str, Any]] = None
        for cmd, output in zip(cleaned, outputs):
            state = self._finalize_state_from_output(
                output,
                command_for_error=cmd,
                silent=silent,
                include_ui=include_ui,
                allow_incomplete=False,
            )
        if state is None:
            raise MachinePayloadError("Machine block missing in prover output.")
        self._attach_term_tree(state)                  # the batch's last reply
        return state

    def send_commands_quiet_final(self, commands: List[str], silent: int = 1) -> Dict[str, Any]:
        """Replay commands with lightweight intermediate machine payloads.

        Fellowship's quiet machine mode avoids serializing the full proof term
        after every replay step.  Intermediate quiet payloads are still parsed
        so errors stop replay immediately; turning quiet mode off emits one full
        final snapshot, which is returned to the caller.
        """
        cleaned = [cmd.strip() for cmd in commands if cmd and cmd.strip()]
        if not cleaned:
            raise ValueError("send_commands_quiet_final requires at least one command")

        with self.lock:
            try:
                self.send_command("machine quiet on.", silent=silent)
            except ProverError as e:
                logger.debug("Quiet replay unavailable; falling back to normal batch replay: %s", e)
                return self.send_commands(cleaned, silent=silent)
            try:
                for cmd in cleaned:
                    self.send_command(cmd, silent=silent)
            except Exception:
                try:
                    self.send_command("machine quiet off.", silent=silent)
                except Exception:
                    pass
                raise
            return self.send_command("machine quiet off.", silent=silent)

    def _finalize_state_from_output(
        self,
        output: str,
        *,
        command_for_error: str,
        silent: int = 1,
        include_ui: bool = False,
        allow_incomplete: bool = False,
    ) -> Dict[str, Any]:
        """Read one reply through the backend and apply the standard state
        side effects: warnings, notes, a refusal raised, the declarations."""
        state = self.backend.state_of(output, command_for_error=command_for_error,
                                      include_ui=include_ui, allow_incomplete=allow_incomplete)
        # warnings/errors from machine payload
        for w in state.get('warnings', []):
            warnings.warn(w)
        # surface notes from machine payload
        for note in state.get('notes', []):
            if self.echo_notes:
                logger.info("Prover note: %s", note)
            else:
                logger.debug("Prover note: %s", note)
        errs = state.get('errors', [])
        if errs:
            # keep last_state for post-mortem, then raise
            self.last_state = state
            raise ProverError("; ".join(errs), ui=self.backend.human_text(output))

        self.last_state = state
        self._update_declarations_from_state(state)
        if silent == 0:
            logger.debug("Machine state: %r", state)
        return state

    
    # ---------------- legacy helpers kept for now ----------------------
    # Deprecated, delete upon tests passing.
    # def _expect_ui(self, command: str) -> str:
    #     try:
    #         self.prover.sendline(command)
    #         self.prover.expect('fsp <')
    #         return self.prover.before
    #     except pexpect.EOF:
    #         print("Error: Unexpected EOF received from the prover process.")
    #         self.close(); raise
    #     except pexpect.TIMEOUT:
    #         print("Error: Prover did not respond in time.")
    #         self.close(); raise

    # def _parse_declare_line(self, line: str) -> Tuple[List[str], Optional[str]]:
    #     decl_str = line[len("declare"):].strip()
    #     if decl_str.endswith('.'): decl_str = decl_str[:-1].strip()
    #     if ':' not in decl_str: return [], None
    #     names_part, type_part = decl_str.split(':', 1)
    #     names = [n.strip() for n in names_part.split(',')]
    #     return names, type_part.strip()

    # def _extract_successfully_defined_names(self, output: str) -> set[str]:
    #     success_pattern = re.compile(r'>\s+([^>]+?)\s+defined\.')
    #     results = set()
    #     for match in success_pattern.finditer(output):
    #         for nm in match.group(1).strip().split(','):
    #             results.add(nm.strip())
    #     return results

    # ------------------------------------------------------------------
    #  Decls sync from machine payload
    # ------------------------------------------------------------------

    def _update_declarations_from_state(self, state: Dict[str, Any]) -> None:
        """Merge `(decls ...)` from machine payload into `self.declarations`.

        Expected shape (per `machine.ml`):
            decls = [ [ ['name', '"A"'], ['kind','sort'], ['sort','"bool"'] ], ... ]

        Values are stored as `Declaration`, a `str` subclass that also carries
        the payload's `kind`.  The kind is what tells a sort apart from a
        proposition, which first-order proof-term resolution depends on.
        """
        decls = state.get('decls')
        if not isinstance(decls, list):
            return
        if kernel_env.backend(self) == "kernel":
            return                  # derived from the kernel's environment (wrap/kernel_env.py)

        def tagged(value: Any, kind: str) -> Any:
            # A payload missing its sort/prop field used to store None; keep
            # that rather than turning it into the string "None".
            return Declaration(value, kind) if isinstance(value, str) else value

        for entry in decls:
            nm   = entry.get('name')
            kind = entry.get('kind')
            if not nm or not kind:
                continue
            if isinstance(nm, str):
                nm = self._unquote(nm)
            if not nm in self.declarations:
                # The value is kept as a Declaration -- a str carrying the kind
                # alongside the text.  Readers that only want the text are
                # unaffected; first-order resolution needs the kind to tell a
                # sort annotation from a proposition, which Fellowship prints
                # identically.
                if kind == 'sort':
                    typ = entry.get('sort')
                    if isinstance(typ, str):
                        typ = self._unquote(typ)
                    self.declarations[nm] = tagged(typ, 'sort')
                    self.bump_revision()
                    logger.info("'%s' : '%s'  declared.", nm, typ)
                elif kind == 'prop':
                    # We store the proposition string for axioms/theorems.
                    pr = entry.get('prop')
                    if isinstance(pr, str):
                        pr = self._as_written(nm, self._unquote(pr))
                    self.declarations[nm] = tagged(pr, 'prop')
                    self.bump_revision()
                    logger.info("'%s' : '%s'  declared.", nm, pr)
                elif kind == 'moxia':
                    # Store the proposition string for refutations (deny).
                    pr = entry.get('prop')
                    if isinstance(pr, str):
                        pr = self._unquote(pr)
                    self.declarations[nm] = tagged(pr, 'moxia')
                    self.bump_revision()
                    logger.info("'%s' : '%s'  denied.", nm, pr)
            

    # def parse_proof_state(self, output):
    #     # Deprecated
    #     # Extract proof term
    #     proof_term_match = re.search(r'Proof term:\s*\n\s*(.*?)\n', output, re.DOTALL)
    #     proof_term = proof_term_match.group(1) if proof_term_match else None

    #     # Extract natural language explanation
    #     nl_match = re.search(r'Natural language:\s*\n\s*(.*?)\n\s*done', output, re.DOTALL)
    #     natural_language = nl_match.group(1) if nl_match else None

    #     # Extract goals
    #     goals_matches = re.findall(r'(\d+) goal[s]? yet to prove!', output)
    #     goals_match = goals_matches[-1] if len(goals_matches)>0 else None
    #     #goals = int(goals_match.group(1)) if goals_match else 0
    #     goals = int(goals_match) if goals_match else 0

    #     # Extract current goal
    #     current_goal_match = re.search(r'\|-----\s*([\d\.])\s*\n\s*([^\r\n]*)', output, re.DOTALL)
    #     current_goal = current_goal_match.group(2).strip() if current_goal_match else None

    #     return {
    #         'proof_term': proof_term,
    #         'natural_language': natural_language,
    #         'goals': goals,
    #         'current_goal': current_goal,
    #     }
    
    def register_decoration(self, name: str, template: str) -> None:
        """Register wrapper-side natural-language decoration metadata."""
        self.decorations[name] = template
        logger.info("'%s' decorated as '%s'.", name, template)

    # -- names ---------------------------------------------------------------

    @property
    def names(self) -> Dict[str, str]:
        """Every name taken in this document, with what took it:
        "declaration", "statement", "recording", "argument" or "debate".
        Scoped like the document itself: `new document` starts a new,
        empty table."""
        return self.doc.names

    def claim_name(self, name: str, kind: str, *, refine: bool = False, dry_run: bool = False) -> None:
        """Take ``name`` for ``kind`` or raise NameClash.

        One namespace for sorts, declared axioms, statements and arguments,
        checked here because only the wrapper sees every name: defeasible
        arguments never reach Fellowship, which silently replaces an
        existing theorem of the same name.  ``refine`` lets a recording
        become its argument and a statement become its witness."""
        if any(name.startswith(p) for p in RESERVED_PREFIXES):
            raise NameClash(
                f"'{name}' starts with a prefix the wrapper reserves for the names it "
                f"generates itself ({', '.join(RESERVED_PREFIXES)}); choose another name."
            )
        if kind == "debate" and SEPARATOR in name:
            raise NameClash(
                f"'{name}' contains '{SEPARATOR}', which separates a debate's name from "
                f"its own names (wrap/prefix.py); choose another name.")
        for reserved in self.doc.local_prefixes:
            if name.startswith(reserved):
                raise NameClash(
                    f"'{name}' starts with '{reserved}', which debate '{reserved[:-len(SEPARATOR)]}' "
                    f"keeps for its own names; choose another name.")
        held = self.names.get(name)
        if held is not None and not (refine and held in _REFINABLE):
            raise NameClash(
                f"'{name}' is already a {held} in this document; names are unique "
                f"per document (`new document` starts a new one)."
            )
        if not dry_run:
            self.names[name] = kind

    def reserve_prefix(self, debate: str, *, dry_run: bool = False) -> None:
        """Keep ``DEBATE__`` for the debate's own names: from now on the
        document refuses any name that starts with it.  Refused if a name
        of the document already does."""
        reserved = prefix(debate)
        taken = sorted(n for n in self.names if n.startswith(reserved))
        if taken:
            raise NameClash(
                f"debate '{debate}' would keep '{reserved}' for its own names, but "
                f"{', '.join(repr(n) for n in taken)} already start(s) with it.")
        if not dry_run:
            self.doc.local_prefixes.add(reserved)

    def claim_declared_names(self, command: str) -> list[str]:
        """The names a `declare N1, N2 : TYPE.` command introduces, all
        taken or none (a clash on one leaves the others free)."""
        match = re.match(r"\s*declare\s+(.+?)\s*:", command)
        if not match:
            return []
        names = [n for n in (n.strip() for n in match.group(1).split(",")) if n]
        for name in names:
            self.claim_name(name, "declaration", dry_run=True)
        for name in names:
            self.claim_name(name, "declaration")
        return names

    def send_top_level(self, command: str, **kwargs) -> Dict[str, Any]:
        """Send a Fellowship command given outside an argument.  A
        ``declare`` takes its names first, so a clash is refused before
        Fellowship sees it, and gives back the ones Fellowship did not
        define.  Fellowship refuses some commands with a note only, and
        those are raised as a ProverError: a declaration it did not define
        (``Symbol C undefined``, ``A is a proposition, not a sort``; its
        signature is what tells), and a proof step - no theorem is open
        outside an argument, so Fellowship asks ``Where is the goal ?``
        (StepOutsideArgument)."""
        names = self.claim_declared_names(command)
        try:
            state = self.send_command(command, **kwargs)
        except BaseException:
            self.release_names(names)
            raise
        if names and not state.get("_need_more_input"):
            undefined = [n for n in names if n not in self.declarations]
            if undefined:
                self.release_names(undefined)
                reason = "; ".join(state.get("notes") or []) or "Fellowship did not define it"
                message = f"'{', '.join(undefined)}' not declared: {reason}"
                # Fellowship's reply does not say it refused: the wrapper does
                ui = state.get("_ui", "")
                raise ProverError(message, ui=f"{message}\n{ui}" if ui else "")
        if state.get("mode") == "idle" and set(state.get("notes") or []) & _NO_GOAL_NOTES:
            word = command.strip().rstrip(".").strip()
            message = (f"'{word}' is a proof step, and no argument is being recorded: "
                       f"start one with `argument NAME : (PROPOSITION).`, or prove a "
                       f"stated claim with `prove NAME.`")
            ui = state.get("_ui", "")
            raise StepOutsideArgument(message, ui=f"{message}\n{ui}" if ui else "")
        return state

    def release_names(self, names: list[str]) -> None:
        """Give back declaration names that did not come into force."""
        for name in names:
            if self.names.get(name) == "declaration" and name not in self.declarations:
                self.names.pop(name)

    def register_argument(self, argument: Any, *, replace: bool = False) -> None:
        """ Register a new argument (i.e. a partial Fellowship proof.)

        An atomic argument (not one the debate operators composed) also
        contributes its hyperedges to the document graph; a composed one
        is a *debate*, named for its issue, and adds nothing - the
        conflicts it names are already in the document (option (i)+(ii)
        of the aida-document-graph decision).

        The name must be free, or held by the recording or statement this
        argument refines; otherwise NameClash, and nothing is registered."""
        # Compiled before anything changes: an argument the document graph
        # cannot take is refused (GraphRefused), not registered without it.
        graph = None if getattr(argument, "composed", False) else self._compile_argument(argument)
        if not (replace and argument.name in self.arguments):
            self.claim_name(argument.name, "argument", refine=True)
        else:
            self.names[argument.name] = "argument"
        # A replacement (a refinement, or a citer replayed after its citation
        # became strict) keeps its position: dict assignment to an existing
        # key does, and registration order is the order unfolding nests
        # scaffolds in.
        self.arguments[argument.name] = argument
        if graph is not None:
            self._merge_into_document(graph, argument)
        self.bump_revision()

    def rebuild_document(self) -> None:
        """Recompile the document graph from the atomic arguments, in
        registration order.  Needed after a replacement: merging cannot take
        an old edge back out, and default markers are not tracked per edge."""
        self.doc.graph = DebateGraph()
        self.doc.graph.declarations = self.declarations
        self.doc.mentions.clear()
        self.doc.graph.mentions = self.doc.mentions
        self.doc.graph.names = self.doc.names
        for argument in self.arguments.values():
            if not getattr(argument, "composed", False):
                self.document_add(argument)
        self.bump_revision()
        logger.debug("Document graph rebuilt: %d edge(s)", len(self.graph.edges))

    # -- the document graph (Phase C) --------------------------------------

    @property
    def graph(self) -> DebateGraph:
        """The document graph."""
        return self.doc.graph

    def typechecked(self) -> dict:
        """The definitions that already replayed in this document, with the
        term Fellowship rebuilt for each (``typecheck_shared``)."""
        return self.doc.typechecked

    @property
    def logic(self) -> str:
        """"lk" (classical, default) or "lj": the document's logic."""
        return self.doc.logic

    @property
    def minimal(self) -> bool:
        """Whether the document's logic is minimal (no ex falso)."""
        return self.doc.minimal

    def document_add(self, argument: Any) -> None:
        """Compile an argument into hyperedges and merge them into the
        document graph; GraphRefused if it cannot be compiled."""
        graph = self._compile_argument(argument)
        if graph is not None:
            self._merge_into_document(graph, argument)

    def _merge_into_document(self, graph: DebateGraph, argument: Any) -> None:
        self.graph.merge(graph)
        self.doc.mentions[argument.name] = [(k, str(graph.nodes[k])) for k in graph.nodes]
        logger.debug("Document graph: +%d edges from '%s'", len(graph.edges), argument.name)

    def require_compilable(self, argument: Any) -> DebateGraph:
        """The hyperedges of one argument's (enriched) body, or GraphRefused.
        ``Argument.execute`` calls it through its ``accept`` hook
        (wrap/registry.py), before Fellowship is asked to hold the argument,
        so that a refusal leaves the prover clean."""
        # A citation is a name leaf in the body; the compiler reads it as an
        # obligation on the cited conclusion, or a strict leaf if Fellowship
        # holds the cited argument (core/dc/cite.py).
        try:
            return compile_debate(argument.body, argument.name,
                                  strict_names=self.declarations.keys(),
                                  strict_kinds=declaration_kinds(self.declarations),
                                  env=tuple(getattr(argument, "referent_env", None) or ()))
        except (DebateCompileError, FirstOrderNotSupported) as e:
            raise GraphRefused(
                f"'{argument.name}' cannot be added to the document graph: {e} "
                f"The argument is not registered.") from e

    def _compile_argument(self, argument: Any):
        """The hyperedges of one argument; None for one not yet executed;
        GraphRefused if it cannot be compiled."""
        if not getattr(argument, "executed", False) or getattr(argument, "body", None) is None:
            return None
        return self.require_compilable(argument)

    # -- debates (core/dc/debate.py, aida-debate-objects) ------------------

    @property
    def debates(self) -> Dict[str, Any]:
        """The recorded debates by name.  They share the document's
        namespace but not its graph: a debate adds no edge."""
        return self.doc.debates

    @property
    def recording_debate(self) -> Optional[str]:
        """The name of the debate being recorded (between its header and
        ``cedat tempus.``), or None."""
        return self.doc.recording_debate

    @recording_debate.setter
    def recording_debate(self, name: Optional[str]) -> None:
        self.doc.recording_debate = name

    def register_debate(self, debate: Any) -> None:
        self.claim_name(debate.name, "debate")
        self.debates[debate.name] = debate

    def debate_graph(self, debate: Any) -> DebateGraph:
        """The graph a debate is compiled from: the document (open scope),
        or the arguments of its closed scope compiled on their own, so
        that what is presumed is what the scope presumes."""
        if debate.scope == "open":
            return self.graph
        graph = DebateGraph()
        graph.declarations = self.declarations
        graph.mentions = self.doc.mentions
        graph.names = self.doc.names
        for name in self.debate_scope(debate):
            argument = self.arguments.get(name)
            compiled = self._compile_argument(argument) if argument else None
            if compiled is not None:
                graph.merge(compiled)
        return graph

    def debate_scope(self, debate: Any) -> Optional[list]:
        """The arguments a closed debate hears - its moves' and,
        transitively, the ones they cite - or None for an open debate,
        which hears the document."""
        if debate.scope == "open":
            return None
        from core.dc.cite import cited_names
        from core.dc.debate import scope_names

        def cited(name):
            argument = self.arguments.get(name)
            body = getattr(argument, "body", None)
            return [n for n in cited_names(body) if n in self.arguments] if body is not None else []

        return scope_names(debate, cited)

    def debate_argument_term(self, debate: Any, argument: Any):
        """The term unfolded for ``argument`` in the debate's context
        (core/dc/debate.py, ``unfold_in_debate``), cached until the document
        or the debate changes."""
        from core.dc.unfold import report_cached
        from core.dc.debate import unfold_in_debate
        key = (self.revision, tuple(str(m) for m in debate.moves))
        found = debate.argument_terms.get(argument.name)
        if found is not None and found[0] == key:
            return report_cached(found[1], f"the term unfolded for '{argument.name}' in debate "
                                           f"'{debate.name}'", self.revision)
        term = unfold_in_debate(self.debate_graph(debate), debate, argument.name,
                                self.issue_of(argument), self.subarguments)
        debate.argument_terms[argument.name] = (key, term)
        return term

    def debate_term(self, debate: Any):
        """The debate's term, cached until the document or the debate
        changes."""
        from core.dc.unfold import report_cached
        from core.dc.debate import unfold_debate
        key = (self.revision, tuple(str(m) for m in debate.moves))
        if debate._term is not None and debate._term[0] == key:
            return report_cached(debate._term[1], f"the term of debate '{debate.name}'", self.revision)
        term = unfold_debate(self.debate_graph(debate), debate, self.subarguments)
        debate._term = (key, term)
        return term

    @staticmethod
    def issue_of(argument: Any):
        """The statement an argument (or debate) is about."""
        side = "context" if getattr(argument, "is_anti", False) else "term"
        env = getattr(argument, "referent_env", None)
        if env:
            # the statement in the argument's referent environment, the
            # import (tasks.org, aida-discourse-referents)
            from core.ac.referents import InContext, entries
            scope = entries(tuple((n, str(s)) for n, s in env), argument.conclusion, argument.name)
            return (canonical_prop(InContext(argument.conclusion, scope)), side)
        return (canonical_prop(argument.conclusion), side)

    def anon_name(self, statement) -> str:
        """The ``anon_k`` name of a statement's debate, allocated on first
        use and kept with the document so the numbers do not shift between
        commands (tasks.org, aida-shared-subarguments, decision 6)."""
        table = self.doc.anon
        if statement not in table:
            table[statement] = f"{ANON_PREFIX}{len(table) + 1}"
        return table[statement]

    def debate_names(self) -> Dict[Any, str]:
        """{statement: name} for the statements exactly one registered
        argument or debate is about: the name the author gave its debate.
        Where several arguments conclude one statement no single name
        denotes the whole debate, and it is left to ``anon_name``."""
        about: Dict[Any, List[str]] = {}
        for name, argument in self.arguments.items():
            if not getattr(argument, "conclusion", None):
                continue
            try:
                about.setdefault(self.issue_of(argument), []).append(name)
            except ValueError:          # a conclusion the graph has no node for
                continue
        return {statement: names[0] for statement, names in about.items() if len(names) == 1}

    # -- revisions and unfolded terms (aida-unfold-entrypoints) -----------

    @property
    def revision(self) -> int:
        """The document's revision: it changes whenever an argument is
        registered (or the document rebuilt) or a declaration is added, so
        a term unfolded or evaluated at an older revision may be stale - a
        new argument can support or attack, a new declaration can make a
        presumption strict or refuted."""
        return self.doc.revision

    def bump_revision(self) -> None:
        self.doc.revision += 1

    def unfolded_term(self, argument: Any):
        """The debate term unfolded for ``argument`` (biased towards it), from
        the cache when it is fresh; None if the argument has no edge of its
        own in the document (a composed debate, or one refused at
        registration)."""
        from core.dc.unfold import argument_edge, unfold_argument, report_cached
        if (getattr(argument, "unfolded_body", None) is not None
                and argument.unfolded_revision == self.revision):
            return report_cached(argument.unfolded_body,
                                 f"the term unfolded for '{argument.name}'", self.revision)
        edge = argument_edge(self.graph, argument.name)
        if edge is None:
            return None
        argument.unfolded_body = unfold_argument(self.graph, edge, self.subarguments)
        argument.unfolded_revision = self.revision
        return argument.unfolded_body

    def issue_term(self, statement):
        """The canonical debate term of ``statement`` (an issue entrypoint),
        cached per revision."""
        from core.dc.unfold import unfold, report_cached
        cache = self.doc.issue_terms
        found = cache.get(statement)
        if found is not None and found[0] == self.revision:
            return report_cached(found[1], "the issue's canonical term", self.revision)
        term = unfold(self.graph, statement, self.subarguments)
        cache[statement] = (self.revision, term)
        return term

    def shared_debate(self, issue, argument: Any = None) -> SharedDebate:
        """The debate of ``issue`` as named sub-debates (core/dc/share.py);
        for ``argument``, an argument with its own edge in the document, the
        debate biased towards it, as its unfolded term is."""
        from core.dc.unfold import argument_edge
        edge = argument_edge(self.graph, argument.name) if argument is not None else None
        return share(self.graph, issue, self.debate_names(), self.anon_name, self.subarguments,
                     top=edge)

    def get_argument(self, name: str) -> Optional[Any]:
        """ Retrieve a registered argument """
        return self.arguments.get(name)
    
    def close(self) -> None:
        """Close the prover, and the debate sessions its document holds."""
        self._close_debate_sessions(self.doc)
        self.backend.close()
