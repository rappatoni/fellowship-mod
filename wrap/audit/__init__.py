"""The background audit: random re-checks by an independent checker.

AI-written (Claude Opus 5.5), 2026-12-08; tasks.org aida-audit-architecture,
the design of kernel/PLAN.md section 7 made general.  A result that some
untrusted component produced (an ADF solver's labellings; later the
kernel's certificates) is *submitted* with a kind and a key.  It is
selected when the hash of kind and key falls under the kind's rate, so the
choice is reproducible and a key is audited at most once.  A selected
result is written to a queue and the call returns at once; a detached
worker at low priority runs the check registered for its kind
(``wrap.audit.checks``), logs every outcome, and on a divergence writes a
report and an alarm (``wrap.audit.worker``).  Sessions surface alarms
(``wrap.audit.alarms``); with ``ACDC_AUDIT_ISSUES=github`` the worker also
opens one GitHub issue per report (``wrap.audit.issues``).

Settings (environment):
- ``ACDC_AUDIT``: ``on`` (default) or ``off``; the test suite runs with it
  off, except the audit's own tests.
- ``ACDC_AUDIT_RATE_<KIND>``: audit 1 in N results of that kind (``1``:
  all, ``0``: none); the default is the kind's own (``checks.register``).
- ``ACDC_AUDIT_DIR``: where the queue, the log, reports and alarms live
  (default ``~/.cache/acdc/audit``).
- ``ACDC_AUDIT_TIMEOUT``: seconds a check may take (default 300).
- ``ACDC_AUDIT_IDLE``: seconds the worker waits for work before it exits
  (default 60).

``python -m wrap.audit`` prints the queue, the latest outcomes and the open
alarms; ``python -m wrap.audit clear ID`` removes an alarm.
"""

import fcntl
import hashlib
import json
import logging
import os
import subprocess
import sys
import time
from pathlib import Path
from typing import Optional

logger = logging.getLogger(__name__)

_ROOT = Path(__file__).resolve().parents[2]


def enabled() -> bool:
    return os.environ.get("ACDC_AUDIT", "on").lower() not in ("off", "0", "no", "false")


def audit_dir() -> Path:
    return Path(os.environ.get("ACDC_AUDIT_DIR") or Path.home() / ".cache" / "acdc" / "audit")


def entry_id(kind: str, key: str) -> str:
    """The name of a result in the queue, the log, reports and alarms."""
    digest = hashlib.sha256((kind + "\0" + key).encode()).hexdigest()
    return f"{kind}-{digest[:16]}"


def rate(kind: str) -> int:
    from wrap.audit.checks import default_rate
    value = os.environ.get(f"ACDC_AUDIT_RATE_{kind.upper()}")
    try:
        return int(value) if value is not None else default_rate(kind)
    except ValueError:
        logger.warning("ACDC_AUDIT_RATE_%s=%r is not a number; using the default", kind.upper(), value)
        return default_rate(kind)


def selected(kind: str, key: str) -> bool:
    n = rate(kind)
    if n <= 0:
        return False
    return int(hashlib.sha256(f"{kind}\0{key}".encode()).hexdigest()[:12], 16) % n == 0


def _dirs(root: Path):
    for sub in ("queue", "seen", "reports", "alarms"):
        (root / sub).mkdir(parents=True, exist_ok=True)


def submit(kind: str, payload: dict, key: str) -> Optional[Path]:
    """Queue ``payload`` for the check of ``kind`` if the audit is on, the
    key is selected and not audited before; start the worker if none runs.
    Returns the queued file, or None.  Never raises: the audit must not
    disturb the session it watches."""
    try:
        if not enabled() or not selected(kind, key):
            return None
        root = audit_dir()
        _dirs(root)
        name = entry_id(kind, key)
        target = root / "queue" / f"{name}.json"
        if target.exists() or (root / "seen" / name).exists():
            return None
        tmp = target.with_suffix(f".tmp{os.getpid()}")
        tmp.write_text(json.dumps({"kind": kind, "key": key, "id": name,
                                   "submitted": time.time(), "payload": payload}))
        os.replace(tmp, target)
        start_worker(root)
        logger.debug("audit: %s queued", name)
        return target
    except Exception as e:                          # pragma: no cover - defensive
        logger.debug("audit: submit failed (%s: %s)", type(e).__name__, e)
        return None


def worker_running(root: Optional[Path] = None) -> bool:
    root = root or audit_dir()
    lock = root / "worker.lock"
    if not lock.exists():
        return False
    with open(lock, "a") as fh:
        try:
            fcntl.flock(fh, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except OSError:
            return True
        fcntl.flock(fh, fcntl.LOCK_UN)
        return False


def start_worker(root: Optional[Path] = None) -> None:
    """Start the detached worker unless one holds the lock."""
    root = root or audit_dir()
    if worker_running(root):
        return
    env = dict(os.environ, ACDC_AUDIT_DIR=str(root),
               PYTHONPATH=os.pathsep.join(p for p in (str(_ROOT), os.environ.get("PYTHONPATH")) if p))
    with open(root / "worker.log", "a") as log:
        subprocess.Popen([sys.executable, "-m", "wrap.audit.worker"], cwd=str(_ROOT), env=env,
                         stdin=subprocess.DEVNULL, stdout=log, stderr=log, start_new_session=True)
