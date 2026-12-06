"""The golden-corpus recorder (kernel/PLAN.md, 6.1).

With ``ACDC_RECORD=DIR`` every Fellowship backend appends JSON lines to
``DIR/raw/<pid>-<n>.jsonl``.  Off (the default), nothing here runs.

- ``attempt``: one proof attempt, from a ``theorem`` or ``antitheorem``
  Fellowship opened to the command that ended it (``qed.``, ``discard
  theorem.``, ``discard all.``, or the end of the process), with the logic
  and the environment in force when it opened (the declarations, denials
  and proved statements, in the order they came into force, as commands),
  every command sent meanwhile with the state Fellowship returned, and
  the term the wrapper sent, when it sent one (``note_sent_term``: a type
  check or a registered term).
- ``toplevel``: a command outside a proof attempt that Fellowship refused
  (an error, a declaration it did not define, a step with no theorem
  open), with the environment in force.
- ``note``: something the wrapper learned about an attempt after it ended
  (``note_result``: the replay's term differs from the term sent).

The recorder only watches: it changes neither a command nor a reply.
kernel/tools/build_corpus.py turns the raw files into the corpus.
"""
import atexit
import itertools
import json
import os
import re
import threading
from typing import Any, Dict, List, Optional

#: Proof terms longer than this are recorded by their hash only, except in
#: the last full state of an attempt.
TERM_LIMIT = 20000

_LOGIC_NOTE = re.compile(r"Current logic:\s*(minimal\s+)?\s*(intuitionistic|classic)")
_DEFINED = re.compile(r"^(.*) defined\.$")
#: Fellowship's notes for a step with no theorem open (tactics.ml,
#: ``Goal_exists false``; instructions.ml, ``What_qed``).
_NO_GOAL = ("Where is the goal ?", "Quid erat demonstrandum?")
_STATE_KEYS = ("mode", "current-goal-index", "goals", "proof-term", "proof-term-hash",
               "errors", "warnings", "notes")
_counter = itertools.count(1)
_lock = threading.Lock()


def recorder_from_env() -> Optional["Recorder"]:
    directory = os.getenv("ACDC_RECORD", "").strip()
    return Recorder(directory) if directory else None


def _source() -> str:
    explicit = os.getenv("ACDC_RECORD_SOURCE")
    if explicit:
        return explicit
    current = os.getenv("PYTEST_CURRENT_TEST", "")
    return re.sub(r"\s+\((setup|call|teardown)\)$", "", current) or "unknown"


def _trim(state: Dict[str, Any], *, keep_term: bool = False) -> Dict[str, Any]:
    out = {k: state[k] for k in _STATE_KEYS if k in state}
    term = out.get("proof-term")
    if isinstance(term, str) and len(term) > TERM_LIMIT and not keep_term:
        out.pop("proof-term")
        out["proof-term-omitted"] = len(term)
    for flag in ("_no_machine_block_ok", "_need_more_input"):
        if state.get(flag):
            out[flag] = True
    return out


def _word(command: str) -> str:
    return command.strip().rstrip(".").strip()


class Recorder:
    """Watches one backend's commands and writes what it saw."""

    def __init__(self, directory: str):
        raw = os.path.join(directory, "raw")
        os.makedirs(raw, exist_ok=True)
        with _lock:
            n = next(_counter)
        self.path = os.path.join(raw, f"{os.getpid()}-{n}.jsonl")
        self.prefix = f"{os.getpid()}-{n}"
        self._attempts = itertools.count(1)
        self._file = None
        # Fellowship starts in intuitionistic, non-minimal logic (core.ml).
        self.logic = {"lj": True, "minimal": False}
        self.env: List[str] = []
        self.attempt: Optional[Dict[str, Any]] = None
        self.last_full: Optional[Dict[str, Any]] = None
        self.pending_sent: Optional[Dict[str, Any]] = None
        self.last_attempt_id: Optional[str] = None
        atexit.register(self.close)

    # -- output --------------------------------------------------------------

    def _write(self, record: Dict[str, Any]) -> None:
        if self._file is None:
            self._file = open(self.path, "a", encoding="utf-8")
        self._file.write(json.dumps(record, ensure_ascii=False) + "\n")
        self._file.flush()

    def close(self) -> None:
        if self.attempt is not None:
            self._end("exit")
        if self._file is not None:
            self._file.close()
            self._file = None

    # -- what the wrapper tells -----------------------------------------------

    def sent_term(self, kind: str, term: str, verbose: str) -> None:
        """The term the wrapper is about to replay: kept for the next
        attempt that opens."""
        self.pending_sent = {"kind": kind, "term": term, "verbose": verbose}

    def result(self, result: str, detail: str = "") -> None:
        if self.last_attempt_id is not None:
            self._write({"type": "note", "attempt": self.last_attempt_id, "result": result,
                         "detail": detail})

    # -- what the backend saw ------------------------------------------------

    def command(self, command: str, state: Dict[str, Any]) -> None:
        word = _word(command)
        errors = list(state.get("errors") or [])
        notes = list(state.get("notes") or [])
        if word in ("lk", "lj", "minimal", "full"):
            for note in notes:
                match = _LOGIC_NOTE.search(note)
                if match:
                    self.logic = {"lj": match.group(2) == "intuitionistic",
                                  "minimal": bool(match.group(1))}
            return
        if word == "discard all":
            if self.attempt is not None:
                self._step(command, state, closing=True)
                self._end("discard-all")
            self.env = []
            return
        if self.attempt is not None:
            self._step(command, state, closing=word in ("discard theorem", "qed"))
            if word == "qed" and not errors and state.get("mode") == "idle" \
                    and any(_DEFINED.match(n) for n in notes):
                self._proved()
                self._end("qed")
            elif word == "discard theorem":
                self._end("discard")
            return
        if word.startswith("machine "):
            return
        if word.startswith(("theorem ", "antitheorem ")):
            if not errors and state.get("mode") == "subgoals":
                self._open(command, state)
            else:
                self._toplevel(command, state)
            return
        if word.startswith(("declare ", "deny ")):
            if not errors and any(_DEFINED.match(n) for n in notes):
                self.env.append(command.strip())
            else:
                self._toplevel(command, state)
            return
        if errors or any(n in _NO_GOAL for n in notes):
            # a refused command, or a step with no theorem open
            self._toplevel(command, state)

    # -- attempts ------------------------------------------------------------

    def _open(self, command: str, state: Dict[str, Any]) -> None:
        self.attempt = {
            "type": "attempt",
            "id": f"{self.prefix}-{next(self._attempts)}",
            "source": _source(),
            "logic": dict(self.logic),
            "env": list(self.env),
            "statement": command.strip(),
            "side": "refutation" if _word(command).startswith("antitheorem") else "proof",
            "opened": _trim(state, keep_term=True),
            "steps": [],
            "sent": self.pending_sent,
        }
        self.pending_sent = None
        self.last_full = _trim(state, keep_term=True) if "proof-term" in state else None

    def _step(self, command: str, state: Dict[str, Any], *, closing: bool = False) -> None:
        """Record one command of the attempt.  The last full state before
        the attempt ends is its result: the state after ``discard theorem.``
        or ``qed.`` no longer lists the sites."""
        assert self.attempt is not None
        self.attempt["steps"].append({"command": command.strip(), "state": _trim(state)})
        if "proof-term" in state and not state.get("errors") and not closing:
            self.last_full = _trim(state, keep_term=True)

    def _proved(self) -> None:
        """A theorem Fellowship now holds: in later environments it is a
        declared statement (``declare``) or a denial (``deny``)."""
        assert self.attempt is not None
        statement = self.attempt["statement"]
        match = re.match(r"\s*(?:anti)?theorem\s+([^\s:]+)\s*:\s*(.*?)\s*\.?\s*$", statement, re.S)
        if match:
            verb = "deny" if self.attempt["side"] == "refutation" else "declare"
            self.env.append(f"{verb} {match.group(1)} : {match.group(2)}.")

    def _end(self, how: str) -> None:
        assert self.attempt is not None
        record = self.attempt
        record["end"] = how
        record["final"] = self.last_full
        self.attempt, self.last_full = None, None
        self.last_attempt_id = record["id"]
        self._write(record)

    def _toplevel(self, command: str, state: Dict[str, Any]) -> None:
        self._write({"type": "toplevel", "source": _source(), "logic": dict(self.logic),
                     "env": list(self.env), "command": command.strip(), "state": _trim(state)})


# -- hooks for the wrapper ------------------------------------------------------

def _recorder_of(session: Any) -> Optional[Recorder]:
    backend = getattr(session, "backend", None)
    return getattr(backend, "recorder", None)


def note_sent_term(session: Any, term: Any, kind: str) -> None:
    """Tell the recorder of ``session``'s backend, if there is one, the term
    about to be replayed.  A no-op unless ACDC_RECORD is set."""
    recorder = _recorder_of(session)
    if recorder is None:
        return
    from copy import deepcopy
    from pres.gen import ProofTermGenerationVisitor
    printed = []
    for verbose in (False, True):
        try:
            printed.append(getattr(ProofTermGenerationVisitor(verbose=verbose).visit(deepcopy(term)),
                                   "pres", None))
        except Exception as e:                       # printing must never stop a replay
            printed.append(f"<unprintable: {type(e).__name__}: {e}>")
    recorder.sent_term(kind, printed[0], printed[1])


def note_result(session: Any, result: str, detail: str = "") -> None:
    """Tell the recorder what the wrapper concluded about the attempt that
    just ended (e.g. ``shape-mismatch``)."""
    recorder = _recorder_of(session)
    if recorder is not None:
        recorder.result(result, detail)
