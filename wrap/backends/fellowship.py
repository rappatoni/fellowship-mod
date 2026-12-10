"""The Fellowship backend: one Fellowship process, spoken to over pipes.

What moved here from wrap/prover.py (kernel/PLAN.md, M0), unchanged in
behaviour: starting the process, writing a command and waiting for its
reply (``ACDC_TIMEOUT``, ``ACDC_GRACE``), giving the process up when it
does not answer, and reading the machine payload of a reply into the
state dictionary the session reads.  What a refusal means, the names,
the derived connectives and the document stay with the session.
"""
import logging
import os
import re
from typing import Any, Dict, List, Optional

try:
    import pexpect
    from pexpect.exceptions import EOF as PexpectEOF, TIMEOUT as PexpectTIMEOUT
except ImportError:          # the Fellowship route is optional (kernel/PLAN.md M9)
    pexpect = None

    class PexpectEOF(Exception):
        """Stands in for pexpect's, which is not installed."""

    class PexpectTIMEOUT(Exception):
        """Stands in for pexpect's, which is not installed."""

#: What the Fellowship route needs beyond the kernel's (kernel/PLAN.md 4.4, M9).
NEEDS = ("the Fellowship route (--backend fellowship or shadow, ACDC_PARSER=lark or shadow, "
         "ACDC_TYPECHECK_ROUTE=replay or shadow) needs the optional extra `fellowship` "
         "(pip install -e '.[fellowship]': pexpect and lark) and a built fsp (make fsp)")

from wrap.backends.base import MachinePayloadError, ProverError
from wrap.sexp_parser import SexpParser

# The session's logger: what the process and its replies log is unchanged.
logger = logging.getLogger('fsp.wrapper')

MACHINE_BLOCK_RE = re.compile(r";;BEGIN_ML_DATA;;(.*?);;END_ML_DATA;;", re.S)

#: The end of one reply in machine mode: the machine block's end, then the
#: prompt.  Waiting for both, not for the prompt alone, keeps a stray prompt
#: (seen once in a while on the first exchange over pipes) from shifting
#: every later reply by one command.
REPLY_END = re.compile(r";;END_ML_DATA;;\s*fsp <")

_LOST_PROCESS = "the prover session is lost: the Fellowship process ended; start a new session"


def human_reply(output: str) -> str:
    """Fellowship's reply as a person reads it: the machine block and any
    stray prompt left out."""
    text = MACHINE_BLOCK_RE.sub("", output).strip()
    while text.startswith("fsp <"):
        text = text[len("fsp <"):].lstrip()
    return text


#: How many Fellowship processes this interpreter has started (under ACDC_BACKEND=kernel the
#: suite asserts that a test starts none: tests/conftest.py).
SPAWNED = 0


def _spawn(prover_cmd: str, env: dict):
    """The Fellowship process.  Pipes by default: a pty limits a line to
    1024 bytes in canonical mode (macOS), so a long command used to hang
    until the timeout (aida-transport-limits).  ACDC_TRANSPORT=pty keeps the
    old pty; ACDC_TIMEOUT (seconds, default 5) is how long one command may
    take before AIDA warns and waits ACDC_GRACE more (FellowshipBackend._await_reply)."""
    if pexpect is None:
        raise ModuleNotFoundError(f"pexpect is not installed: {NEEDS}")
    global SPAWNED
    SPAWNED += 1
    timeout = float(os.getenv("ACDC_TIMEOUT", "5"))
    if os.getenv("ACDC_TRANSPORT", "pipe").lower() == "pty":
        return pexpect.spawn(prover_cmd, encoding='utf-8', timeout=timeout, env=env)
    from pexpect.popen_spawn import PopenSpawn
    return PopenSpawn(prover_cmd, encoding='utf-8', timeout=timeout, env=env)


def _unquote(atom: Any) -> Any:
    if isinstance(atom, str) and len(atom) >= 2 and atom[0] == '"' and atom[-1] == '"':
        return atom[1:-1]
    return atom


class IncompleteReply(Exception):
    """A command sent with ``allow_incomplete`` got no complete reply in
    time: Fellowship may be waiting for the rest of it.  ``text`` is what
    it printed so far."""

    def __init__(self, text: str):
        super().__init__(text)
        self.text = text


class FellowshipBackend:
    """One Fellowship process.  Not thread-safe by itself: the session's
    lock is held around every request."""

    #: Why the process was given up, once a command got no reply even after
    #: the grace period; every later request refuses with it, so that no call
    #: reads a reply meant for an earlier command (aida-prover-timeout-desync).
    lost: Optional[str] = None

    def __init__(self, prover_cmd: str, env: dict):
        self.prover_cmd, self.env = prover_cmd, env
        self.process = _spawn(prover_cmd, env)
        # Start-up is not a command: a slow start is waited out (ACDC_GRACE).
        try:
            self.process.expect(REPLY_END)
        except PexpectTIMEOUT:
            self.process.expect(REPLY_END, timeout=float(os.getenv("ACDC_GRACE", "300")))
        # Pexpect sleeps for 50 ms before every send by default.  Fellowship is
        # already at a stable prompt here and does not perform password-style
        # terminal echo negotiation, so that defensive delay only adds linear
        # latency to proof replay.
        self.process.delaybeforesend = None
        self._sexp = SexpParser()
        #: The golden-corpus recorder (wrap/backends/record.py), when
        #: ACDC_RECORD names a directory; None otherwise.
        from wrap.backends.record import recorder_from_env
        self.recorder = recorder_from_env(prover_cmd)

    # -- the process ---------------------------------------------------------

    def _await_reply(self, what: str) -> None:
        """Wait for Fellowship's reply to ``what``.  A command that takes
        longer than ACDC_TIMEOUT is waited for ACDC_GRACE seconds more
        (default 300), with a warning: giving up earlier would leave the late
        reply in the pipe, to be read as the answer to the next command.  If
        it still does not answer, the process is killed and the session is
        lost."""
        if self.lost:
            raise ProverError(self.lost)
        try:
            self.process.expect(REPLY_END)
            return
        except PexpectTIMEOUT:
            grace = float(os.getenv("ACDC_GRACE", "300"))
            logger.warning("Fellowship has not answered %s within %s s (ACDC_TIMEOUT); "
                           "waiting up to %s s more (ACDC_GRACE)", what, self.process.timeout, grace)
        try:
            self.process.expect(REPLY_END, timeout=grace)
        except PexpectTIMEOUT as e:
            self.lost = (f"the prover session is lost: Fellowship did not answer {what} within "
                         f"ACDC_TIMEOUT + ACDC_GRACE seconds and was stopped; start a new session")
            logger.error("%s", self.lost)
            self._kill()
            raise ProverError(self.lost) from e

    def _kill(self) -> None:
        proc = getattr(self.process, "proc", None)
        try:
            if proc is not None:
                proc.kill()
            else:
                self.process.terminate(force=True)
        except Exception:                               # already gone
            pass

    def _reply(self) -> str:
        """The text of the reply just read: what came before the match and
        the matched machine-block end, without the prompt."""
        after = getattr(self.process, "after", None)
        after = after if isinstance(after, str) else ""
        return self.process.before + after[: after.rfind("fsp <")] if after else self.process.before

    def request(self, command: str, *, allow_incomplete: bool = False) -> str:
        """Write one command (as Fellowship receives it) and return the text
        of its reply.  ProverError if the process does not answer or has
        gone; IncompleteReply if ``allow_incomplete`` and no complete reply
        came in time."""
        stripped = command.strip()
        logger.log(5, ">> %s", stripped)
        if self.lost:
            raise ProverError(self.lost)
        try:
            # One write: Fellowship prints a prompt for each newline it reads,
            # and a newline arriving apart from its command can put that prompt
            # at the head of the reply.
            self.process.send(command + "\n")
            if allow_incomplete:
                self.process.expect(REPLY_END)
            else:
                self._await_reply(f"command {stripped[:80]!r}")
        except PexpectTIMEOUT as e:
            if allow_incomplete:
                # The prover may be waiting for a continuation line / trailing '.'
                # and thus has not printed the prompt yet.
                raise IncompleteReply(getattr(self.process, "before", "")) from e
            logger.error("pexpect timeout on command %r: %s", command, e)
            raise ProverError(f"Prover I/O timeout (possible incomplete command): {e}") from e
        except PexpectEOF as e:
            logger.error("pexpect EOF on command %r: %s", command, e)
            self.lost = _LOST_PROCESS
            if self.recorder is not None:
                self.recorder.lost(command, self.lost)
            raise ProverError(f"Prover I/O EOF: {e}") from e
        except OSError as e:                     # BrokenPipeError: the process is gone
            self.lost = _LOST_PROCESS
            logger.error("%s (%s on command %r)", self.lost, type(e).__name__, command)
            if self.recorder is not None:
                self.recorder.lost(command, self.lost)
            raise ProverError(self.lost) from e

        output = self._reply()
        logger.log(5, "<< %s", output)
        return output

    def request_batch(self, commands: List[str]) -> List[str]:
        """Write the commands in one block, then read one reply per command;
        the texts of the replies, in order."""
        block = "\n".join(commands)
        logger.log(5, ">> batch(%d)\n%s", len(commands), block)
        outputs: List[str] = []
        if self.lost:
            raise ProverError(self.lost)
        try:
            self.process.send(block + "\n")
            for _cmd in commands:
                self._await_reply(f"command {_cmd[:80]!r} of a batch")
                outputs.append(self._reply())
        except PexpectTIMEOUT as e:
            logger.error("pexpect timeout on command batch %r: %s", commands, e)
            raise ProverError(f"Prover I/O timeout during command batch: {e}") from e
        except PexpectEOF as e:
            logger.error("pexpect EOF on command batch %r: %s", commands, e)
            self.lost = _LOST_PROCESS
            raise ProverError(f"Prover I/O EOF during command batch: {e}") from e
        except OSError as e:                     # BrokenPipeError: the process is gone
            self.lost = _LOST_PROCESS
            logger.error("%s (%s on a command batch)", self.lost, type(e).__name__)
            raise ProverError(self.lost) from e

        logger.log(5, "<< batch %s", "".join(outputs))
        return outputs

    def close(self) -> None:
        """Ask Fellowship to quit and release the process."""
        if self.recorder is not None:
            self.recorder.close()
        try:
            self.process.send('quit.\n')
        except OSError:                            # Fellowship has already gone
            pass
        finally:
            close = getattr(self.process, "close", None)
            if close is not None:
                close()
            else:                                  # a pipe process
                proc = self.process.proc
                try:
                    proc.wait(timeout=2)
                except Exception:
                    proc.kill()

    # -- replies -------------------------------------------------------------

    def human_text(self, output: str) -> str:
        """The reply as a person reads it (the ``ui`` of a ProverError)."""
        return human_reply(output)

    def state_of(self, output: str, *, command_for_error: str, include_ui: bool = False,
                 allow_incomplete: bool = False) -> Dict[str, Any]:
        """The state dictionary of one reply: the machine payload read, plain
        parse errors merged in, and Fellowship's text as ``_ui`` when asked
        for.  MachinePayloadError if a reply has no machine block and is not
        a safe no-op."""
        state = self._extract_machine_block(output)
        if state is None:
            if allow_incomplete:
                # Some commands are dot-terminated. Fellowship may return to the prompt
                # before emitting a machine block, waiting for further input (e.g. a lone '.')
                # to complete the command.
                state = {"_need_more_input": True}
                if include_ui:
                    state["_ui"] = MACHINE_BLOCK_RE.sub("", output).strip()
            else:
                logger.error("Machine block missing in prover output for command %r", command_for_error)
                raise MachinePayloadError("Machine block missing in prover output.")

        # If there's no machine block, only allow continuing when we can prove it's a no-op
        # (currently: plaintext parse error detected) OR when the caller explicitly allows
        # dot-terminated / multi-line commands.
        if (not MACHINE_BLOCK_RE.search(output)) and not (state.get('_no_machine_block_ok') or allow_incomplete):
            logger.error("No machine block and no safe no-op indicator for command %r", command_for_error)
            raise MachinePayloadError("Machine block missing in prover output (possible desync).")

        if include_ui:
            # Keep prover UI text for interactive mode.
            state['_ui'] = MACHINE_BLOCK_RE.sub('', output).strip()
            # Also surface extracted plaintext parse errors explicitly so the CLI can show
            # a crisp error even if Fellowship's surrounding UI text is noisy.
            if state.get('_no_machine_block_ok') and state.get('errors'):
                state['_plain_errors'] = list(state.get('errors') or [])
        if self.recorder is not None:
            self.recorder.command(command_for_error, state)
        return state

    @staticmethod
    def _extract_plain_errors(output: str) -> Optional[List[str]]:
        # Capture “fsp < Line …, character …” + following “Parse error …”
        pat_block = re.compile(
            r'(?m)(?s)^\s*(?:fsp\s*<\s*)?Line\s+\d+,\s*character\s+\d+:[^\n]*\n\s*\.?\s*Parse error:[^\n]*'
        )
        hits = [m.group(0).strip() for m in pat_block.finditer(output)]
        # Also capture any standalone “Parse error:” lines
        pat_line = re.compile(r'(?mi)^\s*Parse error:[^\n]*$')
        hits += [m.group(0).strip() for m in pat_line.finditer(output)]
        return hits or None

    def _extract_machine_block(self, output: str) -> Optional[Dict[str, Any]]:
        # There can be multiple machine blocks in one prover turn; pick the last.
        matches = list(MACHINE_BLOCK_RE.finditer(output))
        state: Optional[Dict[str, Any]] = None
        if matches:
            payload = matches[-1].group(1).strip().encode('utf-8')
            sexp = self._sexp.parse(payload)
            state = state_from_sexp(sexp)
        else:
            state = {}

        # Merge plaintext parse errors regardless of machine block presence.
        # Important: if we have ONLY plaintext parse errors and no machine block,
        # this is a safe no-op (Fellowship rejects the command before changing state).
        errs = self._extract_plain_errors(output)
        if errs:
            state['errors'] = (state.get('errors', []) if state is not None else []) + errs
            state.setdefault('_no_machine_block_ok', not matches)

        # If truly nothing present, signal None
        if not state:
            return None
        return state


def state_from_payload(payload: str) -> Dict[str, Any]:
    """The state dictionary of one machine payload given as text."""
    return state_from_sexp(SexpParser().parse(payload.encode("utf-8")))


def state_from_sexp(sexp: Any) -> Dict[str, Any]:
    """Maps the S-exp structure of a machine payload to a dict.

    The raw S-exp is kept for debugging purposes. Declarations and goals are
    handled both for the case of a single declaration/goal and for lists of
    them.
    """
    if not isinstance(sexp, list) or not sexp or sexp[0] != 'state':
        raise ValueError(f"unexpected payload root: {sexp!r}")
    out: Dict[str, Any] = {"raw": sexp}

    for item in sexp[1:]:
        if not isinstance(item, list) or not item:
            continue
        key = item[0]
        if key == 'decls':
            entries = []
            for entry in item[1:]:
                if isinstance(entry, list):
                    entries.append(_kv_list_to_dict(entry))
            out['decls'] = entries
        elif len(item) == 2 and isinstance(item[1], (str, list)):
            out[key] = item[1]
            continue
        # variadic lists like: (decls <entry> <entry> ...)
        elif key == 'goals':
            goals = []
            for g in item[1:]:
                if isinstance(g, list) and g and g[0] == 'goal':
                    goals.append(g)
                else:
                    import warnings
                    warnings.warn('Unable to convert goal list to dict')
            out['goals'] = goals
        elif key == 'messages':
            errs, warns, notes = [], [], []
            for sub in item[1:]:
                if isinstance(sub, list) and sub:
                    tag = sub[0]
                    vals = []
                    for v in sub[1:]:
                        if isinstance(v, str):
                            vals.append(_unquote(v))
                    if tag == 'errors':
                        errs = vals
                    elif tag == 'warnings':
                        warns = vals
                    elif tag == 'notes':
                        notes = vals
            out['errors'] = errs
            out['warnings'] = warns
            out['notes'] = notes
        else:
            # keep raw for anything we don't special-case yet
            out[key] = item[1:]

    return out


def _kv_list_to_dict(node) -> Dict[str, Any]:
    """Convert a list like [(k v) (k v) ...] into a dict {k: v}."""
    out = {}
    for el in node:
        if isinstance(el, list) and len(el) == 2 and isinstance(el[0], str):
            out[el[0]] = el[1]
    return out
