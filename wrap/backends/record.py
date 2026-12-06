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
#: Fellowship's note when ``discard all`` succeeds (instructions.ml:102).
_DISCARD_ALL_NOTES = ("Pulling out. Prover reset.",)


def _success_note(note: str) -> bool:
    """The notes of a top-level command that succeeded (instructions.ml:
    Defined, Logic_switch, Discard_all, Discard_theorem); any other note
    from the top level is a refusal (SPEC Part D)."""
    return bool(_DEFINED.match(note)) or note.startswith("Current logic:") \
        or note in _DISCARD_ALL_NOTES or note == "Pulling out: trashing the current proof."
_STATE_KEYS = ("mode", "current-goal-index", "goals", "proof-term", "proof-term-hash",
               "errors", "warnings", "notes")
_counter = itertools.count(1)
_lock = threading.Lock()


def recorder_from_env(prover_cmd: str = "") -> Optional["Recorder"]:
    directory = os.getenv("ACDC_RECORD", "").strip()
    return Recorder(directory, prover_cmd) if directory else None


def _binary(prover_cmd: str) -> Dict[str, Any]:
    """The Fellowship binary a backend runs, by path and SHA-256: every raw
    file starts with it, so that a corpus never mixes binaries (gate G0,
    condition 4)."""
    import hashlib
    import shlex
    try:
        path = os.path.abspath(shlex.split(prover_cmd)[0])
        with open(path, "rb") as f:
            return {"fsp": path, "sha256": hashlib.sha256(f.read()).hexdigest()}
    except (OSError, IndexError, ValueError):
        return {"fsp": prover_cmd, "sha256": None}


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

    def __init__(self, directory: str, prover_cmd: str = ""):
        self.binary = _binary(prover_cmd)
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
            self._file.write(json.dumps(dict(self.binary, type="meta")) + "\n")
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
        first = word.split()[0] if word.split() else ""
        errors = list(state.get("errors") or [])
        notes = list(state.get("notes") or [])
        refused_here = bool(errors) or any(not _success_note(n) for n in notes)
        if first in ("lk", "lj", "minimal", "full"):
            for note in notes:
                match = _LOGIC_NOTE.search(note)
                if match:
                    self.logic = {"lj": match.group(2) == "intuitionistic",
                                  "minimal": bool(match.group(1))}
            # refused: too late, or given an argument (instructions.ml:115-125)
            if self.attempt is not None:
                self._step(command, state)
                if state.get("mode") == "idle":
                    # a switch inside a proof leaves Fellowship idle: the proof is abandoned
                    self._end("abandoned")
            elif refused_here:
                self._toplevel(command, state)
            return
        if word.split()[:2] == ["discard", "all"]:
            refused = bool(errors) or any(n not in _DISCARD_ALL_NOTES for n in notes)   # given an argument
            if self.attempt is not None:
                self._step(command, state, closing=not refused)
                if not refused:
                    self._end("discard-all")
            elif refused:
                self._toplevel(command, state)
            if not refused:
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
        if first == "machine":
            return
        if first in ("theorem", "antitheorem"):
            if not errors and state.get("mode") == "subgoals":
                self._open(command, state)
            else:
                self._toplevel(command, state)
            return
        if first in ("declare", "deny"):
            if not errors and any(_DEFINED.match(n) for n in notes):
                self.env.append(command.strip())
            else:
                self._toplevel(command, state)
            return
        if refused_here:
            # a refused command, or a step with no theorem open
            self._toplevel(command, state)

    def lost(self, command: str, message: str) -> None:
        """The process ended on ``command`` (Fellowship crashed): the
        command is the attempt's last step, or a refused top-level command."""
        state = {"lost": message}
        if self.attempt is not None:
            self.attempt["steps"].append({"command": command.strip(), "state": state})
            self._end("process-ended")
        else:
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
