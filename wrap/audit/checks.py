"""The checks of the background audit, one per kind of result.

AI-written (Claude Opus 5.5), 2026-12-08; tasks.org aida-audit-architecture.
A check takes a submitted payload and a timeout and returns an ``Outcome``.
Modules that define checks register them on import; the worker imports the
modules in ``CHECK_MODULES`` (and those named in ``ACDC_AUDIT_CHECKS``,
comma-separated) before it starts.
"""

import logging
import os
from dataclasses import dataclass, field
from importlib import import_module
from typing import Callable, Dict

#: Modules whose import registers the checks the worker knows.
CHECK_MODULES = ("wrap.audit.labeller", "wrap.audit.kernel")

VERDICTS = ("agree", "diverge", "inconclusive")


@dataclass
class Outcome:
    """What a check found.

    ``verdict``: agree, diverge or inconclusive (a tool missing, timed out
    or failed).  ``summary``: one line for the log and the alarm.
    ``details``: a JSON-able dict for the log.  ``files``: name -> text,
    written into the report of a divergence.  ``public_body``: the text
    that may go to a public issue - nothing in it may reveal the debate
    (statement text, names); None means no issue may be opened."""
    verdict: str
    summary: str
    details: dict = field(default_factory=dict)
    files: Dict[str, str] = field(default_factory=dict)
    public_body: str = None

    def __post_init__(self):
        if self.verdict not in VERDICTS:
            raise ValueError(f"verdict must be one of {VERDICTS}, got {self.verdict!r}")


_CHECKS: Dict[str, Callable] = {}
_RATES: Dict[str, int] = {}


def register(kind: str, check: Callable, rate: int = 20) -> None:
    """``check(payload, timeout) -> Outcome`` for results of ``kind``,
    audited 1 in ``rate`` by default."""
    _CHECKS[kind] = check
    _RATES[kind] = rate


def check_for(kind: str):
    return _CHECKS.get(kind)


def default_rate(kind: str) -> int:
    load()
    return _RATES.get(kind, 20)


def load() -> None:
    """Import the modules that register checks; one that cannot be imported
    is skipped (its kind then has no check: an inconclusive outcome)."""
    names = list(CHECK_MODULES) + [m for m in os.environ.get("ACDC_AUDIT_CHECKS", "").split(",") if m]
    for name in names:
        try:
            import_module(name)
        except ImportError as e:
            logging.getLogger("wrap.audit").debug("audit: no checks from %s (%s)", name, e)
