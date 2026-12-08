"""The audit's worker: ``python -m wrap.audit.worker``.

AI-written (Claude Opus 5.5), 2026-12-08; tasks.org aida-audit-architecture.
One instance at a time (a lock file), at the lowest priority, detached from
the session that started it.  It takes queued results oldest first, runs
the check registered for each kind, appends the outcome to ``audit.jsonl``,
and on a divergence writes ``reports/ID/`` (the payload, each tool's input
and output, ``REPORT.md``) and ``alarms/ID.alarm``, then offers the report
to the issue hook.  A check that raises is an inconclusive outcome, never
the worker's end.  It exits after ``ACDC_AUDIT_IDLE`` seconds without work.
"""

import fcntl
import json
import os
import sys
import time
import traceback
from pathlib import Path

from wrap.audit import audit_dir, _dirs
from wrap.audit import checks
from wrap.audit.checks import Outcome


def _log(root: Path, line: str) -> None:
    with open(root / "worker.log", "a") as fh:
        fh.write(time.strftime("%Y-%m-%d %H:%M:%S ") + line + "\n")


def process(root: Path, path: Path, timeout: float) -> Outcome:
    """Check one queued result and record what was found."""
    item = json.loads(path.read_text())
    kind, name = item["kind"], item["id"]
    started = time.time()
    check = checks.check_for(kind)
    if check is None:
        outcome = Outcome("inconclusive", f"no check is registered for the kind {kind!r}")
    else:
        try:
            outcome = check(item["payload"], timeout)
        except Exception as e:
            outcome = Outcome("inconclusive", f"the check failed: {type(e).__name__}: {e}",
                              details={"traceback": traceback.format_exc()[-2000:]})
    record = {"time": time.strftime("%Y-%m-%dT%H:%M:%S"), "id": name, "kind": kind,
              "verdict": outcome.verdict, "summary": outcome.summary,
              "seconds": round(time.time() - started, 3), "details": outcome.details}
    with open(root / "audit.jsonl", "a") as fh:
        fh.write(json.dumps(record, default=repr) + "\n")
    if outcome.verdict == "diverge":
        report = root / "reports" / name
        report.mkdir(parents=True, exist_ok=True)
        (report / "payload.json").write_text(json.dumps(item, indent=1, default=repr))
        for filename, text in outcome.files.items():
            (report / filename).write_text(text)
        (report / "REPORT.md").write_text(
            f"# Audit divergence: {name}\n\n{outcome.summary}\n\n"
            f"- kind: {kind}\n- found: {record['time']}\n\n"
            + (outcome.public_body or "") + "\n")
        if outcome.public_body is not None:
            (report / "public.md").write_text(outcome.public_body)
        (root / "alarms" / f"{name}.alarm").write_text(json.dumps(
            {"id": name, "kind": kind, "summary": outcome.summary, "report": str(report)}))
        from wrap.audit import issues
        issues.offer(report, name, kind, outcome)
    (root / "seen" / name).touch()
    path.unlink()
    return outcome


def run(root: Path) -> None:
    _dirs(root)
    lock = open(root / "worker.lock", "a")
    try:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except OSError:
        return                                      # another worker runs
    try:
        os.nice(19)
    except OSError:
        pass
    checks.load()
    timeout = float(os.environ.get("ACDC_AUDIT_TIMEOUT", "300"))
    idle_limit = float(os.environ.get("ACDC_AUDIT_IDLE", "60"))
    idle_since = time.time()
    _log(root, f"worker {os.getpid()} started")
    while True:
        queued = sorted((root / "queue").glob("*.json"), key=lambda p: p.stat().st_mtime)
        if not queued:
            if time.time() - idle_since > idle_limit:
                break
            time.sleep(0.5)
            continue
        for path in queued:
            try:
                outcome = process(root, path, timeout)
                _log(root, f"{path.stem}: {outcome.verdict}: {outcome.summary}")
            except Exception as e:                  # a broken queue file: set it aside
                _log(root, f"{path.name}: {type(e).__name__}: {e}")
                path.rename(path.with_suffix(".broken"))
        idle_since = time.time()
    _log(root, f"worker {os.getpid()} idle, exiting")


if __name__ == "__main__":
    run(Path(sys.argv[1]) if len(sys.argv) > 1 else audit_dir())
