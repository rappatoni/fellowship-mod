"""The kernel backend and the shadow backend (kernel/PLAN.md 4.4, M7).

``KernelBackend`` executes every command in process, through the proof-state engine
(``aida_kernel.Session``, crate ``aida-proofstate``): no Fellowship process is started.  Its
reply is the machine payload Fellowship would give, read by the same code
(``state_from_payload``), so the session treats both backends alike; the text for people comes
from ``wrap/goal_display.py``.

``ShadowBackend`` (ACDC_BACKEND=shadow) sends every command to Fellowship, whose reply the
session uses, and to the kernel, and compares the two states (``wrap/backends/compare.Comparison``).
A difference no divergence explains is recorded as in ``core/ac/kernel_tree.py``
(``ACDC_SHADOW_LOG``; it fails the test that caused it).  After D-19 (a mark only) the comparison
goes on, after D-18 (a logic switch inside a proof) it drops the kernel's proof as Fellowship did
and goes on; after any other difference the two are no longer in step and the comparison resumes
at the next ``discard all``, where the kernel's session starts afresh.  In quiet mode the shadow
compares what the replies show (no goals); the full states are compared when quiet mode ends.
AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import logging
from typing import Any, Dict, List, Optional

from wrap.backends.base import MachinePayloadError
from wrap.backends.compare import _LEAF_STEP

logger = logging.getLogger("fsp.wrapper")

BEGIN, END = ";;BEGIN_ML_DATA;; ", " ;;END_ML_DATA;;"


def _payload(output: str) -> str:
    i, j = output.rfind(BEGIN.strip()), output.rfind(END.strip())
    if i < 0 or j < i:
        raise MachinePayloadError("Machine block missing in the kernel's reply.")
    return output[i + len(BEGIN.strip()):j].strip()


#: What the kernel backend needs, said when it is missing (``acdc`` prints it and exits).
NEEDS_KERNEL = ("the kernel's module aida_kernel is not installed: build it with `make kernel` "
                "(it needs Rust: https://rustup.rs), or use the Fellowship route: "
                "acdc --backend fellowship (with fsp and the extra `fellowship`)")


class KernelBackend:
    """The proof-state engine of the kernel, in process."""

    process = None
    lost: Optional[str] = None
    recorder = None

    def __init__(self, kernel: Any = None, *, with_decls: bool = False, env: Any = None):
        try:
            import aida_kernel
        except ImportError as e:       # the default backend without its module (G7 condition 4)
            raise ModuleNotFoundError(NEEDS_KERNEL) from e
        self.kernel = kernel if kernel is not None else aida_kernel.Kernel()
        self.session = self.kernel.session(env)
        self.session.with_decls = with_decls
        self.with_decls = with_decls

    def spawn(self, *, env: Any = None) -> "KernelBackend":
        """A backend for a debate session: a new engine session in the same kernel."""
        return KernelBackend(self.kernel, with_decls=self.with_decls, env=env)

    def restart(self) -> None:
        """A new engine session in the logic of the old one: Fellowship keeps its logic across
        ``discard all``, which the caller sends next."""
        old = self.session.env()
        self.session = self.kernel.session()
        self.session.with_decls = self.with_decls
        self.session.request(f"{old.logic}.")
        self.session.request("minimal." if old.minimal else "full.")

    def request(self, command: str, *, allow_incomplete: bool = False) -> str:
        from wrap.backends.fellowship import IncompleteReply
        stripped = command.strip()
        if allow_incomplete and not stripped.endswith("."):
            raise IncompleteReply("")         # Fellowship would wait for the rest
        logger.log(5, ">> %s", stripped)
        payload = self.session.request(stripped)
        if stripped.rstrip(".").strip() == "qed":
            # the background audit (wrap/audit/kernel.py, kernel/PLAN.md §7)
            from wrap.audit.kernel import submit_from_engine
            submit_from_engine(self.session)
        return BEGIN + payload + END

    def request_batch(self, commands: List[str]) -> List[str]:
        return [self.request(c) for c in commands]

    def term_tree(self):
        """The term the last reply printed, as the engine holds it (kernel/PLAN.md 4.4,
        ``proof-term-tree``): an ``aida_kernel.TermTree`` whose ``tuples()`` is the wrapper's
        tree, or None."""
        return self.session.term_tree()

    def close(self) -> None:
        pass

    def state(self, output: str) -> Dict[str, Any]:
        from wrap.backends.fellowship import state_from_payload
        return state_from_payload(_payload(output))

    def human_text(self, output: str) -> str:
        from wrap.goal_display import human
        try:
            return human(self.state(output))
        except Exception:                          # the text for people never fails a reply
            return ""

    def state_of(self, output: str, *, command_for_error: str, include_ui: bool = False,
                 allow_incomplete: bool = False) -> Dict[str, Any]:
        state = self.state(output)
        if include_ui:
            from wrap.goal_display import human
            state["_ui"] = human(state)
        return state


class ShadowBackend:
    """Fellowship answers; the kernel's answer is compared with it."""

    def __init__(self, fellowship: Any, kernel: KernelBackend):
        self.fellowship, self.kernel = fellowship, kernel
        from wrap.backends.compare import Comparison
        import aida_kernel
        self.comparison = Comparison(send_kernel=self._kernel_alone, instances=aida_kernel.instances)
        self._quiet = False

    def _kernel_alone(self, command: str) -> None:
        self.kernel.request(command)

    # what the session reads of its backend is Fellowship's
    @property
    def process(self):
        return self.fellowship.process

    @property
    def lost(self) -> Optional[str]:
        return self.fellowship.lost

    @property
    def recorder(self):
        return self.fellowship.recorder

    def spawn(self, fellowship: Any) -> "ShadowBackend":
        return ShadowBackend(fellowship, self.kernel.spawn())

    def _shadow(self, command: str, output: str) -> None:
        from core.ac import kernel_tree
        from wrap.backends.fellowship import state_from_payload
        word = command.strip().rstrip(".").strip()
        if word == "discard all" and not self.comparison.in_step:
            self.kernel.restart()
        if not self.comparison.in_step and word != "discard all":
            return
        if word in ("machine quiet on", "machine quiet off"):
            self._quiet = word.endswith("on")
        elif self._quiet and _LEAF_STEP.match(command):
            # a quiet reply has no goals, so the kernel's goal before `axiom` or `moxia` is asked
            # for (the kernel alone, its printing only) to predict D-01 (P37 review, condition 3)
            try:
                full = self.kernel.state(self.kernel.request("machine quiet off."))
                self.kernel.request("machine quiet on.")
                self.comparison.kernel_before = full if "goals" in full else None
            except Exception:
                self.comparison.kernel_before = None
        try:
            mine = self.kernel.state(self.kernel.request(command))
        except Exception as e:
            mine = {"errors": [f"the kernel's reply could not be read: {e!r}"]}
        try:
            theirs = state_from_payload(_payload(output))
        except Exception:
            return                     # no machine block (a parse error): nothing to compare
        verdict, diffs = self.comparison.step(command, theirs, mine)
        kernel_tree.count("backend", verdict)
        if verdict == "differ":
            kernel_tree.record_mismatch(
                "backend", command=command.strip(),
                fields=[(f, repr(a)[:2000], repr(b)[:2000]) for f, a, b in diffs])
        elif verdict not in ("same", "D-19", "D-18"):
            logger.debug("shadow backend: %s at %r; not compared until `discard all`", verdict, command)

    def request(self, command: str, *, allow_incomplete: bool = False) -> str:
        output = self.fellowship.request(command, allow_incomplete=allow_incomplete)
        self._shadow(command, output)
        return output

    def request_batch(self, commands: List[str]) -> List[str]:
        outputs = self.fellowship.request_batch(commands)
        for c, o in zip(commands, outputs):
            self._shadow(c, o)
        return outputs

    def close(self) -> None:
        self.fellowship.close()

    def human_text(self, output: str) -> str:
        return self.fellowship.human_text(output)

    def state_of(self, output: str, **kwargs) -> Dict[str, Any]:
        return self.fellowship.state_of(output, **kwargs)
