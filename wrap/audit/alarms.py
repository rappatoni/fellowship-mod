"""How a session learns of the audit's alarms.

AI-written (Claude Opus 5.5), 2026-12-08; tasks.org aida-audit-architecture.
``check()`` looks at the alarm files when a session starts and at most every
few seconds afterwards (``wrap.service`` calls it inside each operation).
Each alarm is logged once per process as a WARNING on the logger
``wrap.audit``, its message beginning ``audit_alarm:`` - so the service puts
it into the operation's ``diagnostics`` (logger ``wrap.audit``, a stable
marker without a change to the JSON format) and the CLI prints it as one
line.  An alarm stays until it is removed (``python -m wrap.audit clear ID``).
"""

import json
import logging
import time

from wrap.audit import audit_dir

logger = logging.getLogger("wrap.audit")

MARKER = "audit_alarm"
_INTERVAL = 5.0
_last = 0.0
_told = set()


def open_alarms():
    """[(id, summary, report)] of the alarm files, oldest first."""
    folder = audit_dir() / "alarms"
    if not folder.is_dir():
        return []
    found = []
    for path in sorted(folder.glob("*.alarm"), key=lambda p: p.stat().st_mtime):
        try:
            data = json.loads(path.read_text())
            found.append((data.get("id", path.stem), data.get("summary", ""), data.get("report", "")))
        except (OSError, ValueError):
            found.append((path.stem, "(unreadable alarm file)", ""))
    return found


def check(force: bool = False) -> int:
    """Log every alarm not yet told in this process; returns how many."""
    global _last
    now = time.monotonic()
    if not force and now - _last < _INTERVAL:
        return 0
    _last = now
    told = 0
    try:
        alarms = open_alarms()
    except OSError:
        return 0
    for name, summary, report in alarms:
        if name in _told:
            continue
        _told.add(name)
        told += 1
        logger.warning("%s: %s - an independent re-check disagreed with a result AIDA used "
                       "(report: %s; remove with: python -m wrap.audit clear %s)",
                       MARKER, summary, report, name)
    return told


def clear(name: str) -> bool:
    path = audit_dir() / "alarms" / f"{name}.alarm"
    if path.exists():
        path.unlink()
        _told.discard(name)
        return True
    return False
