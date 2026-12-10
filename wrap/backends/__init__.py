"""Backends: what executes the commands of a session (kernel/PLAN.md, 4.4).

A session (wrap/prover.py, ``ProverWrapper``) holds the document and the
wrapper's semantics: names, derived connectives, the logic head, what a
refusal means.  Its backend executes the commands of Fellowship's command
language and returns what was answered, as the state dictionary the
session reads (``mode``, ``current-goal-index``, ``goals``,
``proof-term``, ``decls``, ``errors``, ``warnings``, ``notes``, ``_ui``).

- fellowship.py: ``FellowshipBackend``, the Fellowship process spoken to
  over pipes, and the reader of its machine payloads.
- record.py: the recorder (``ACDC_RECORD=DIR``) that writes every command
  with the state it got, and every proof attempt with its outcome, for
  the kernel's golden corpus (kernel/PLAN.md, 6.1).
- base.py: the exceptions every backend raises.
"""
from wrap.backends.base import MachinePayloadError, ProverError
from wrap.backends.fellowship import FellowshipBackend

__all__ = ["FellowshipBackend", "MachinePayloadError", "ProverError"]
