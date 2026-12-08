"""``python -m wrap.audit [status | clear ID]``: the audit's state.

AI-written (Claude Opus 5.5), 2026-12-08; tasks.org aida-audit-architecture.
"""

import json
import sys

from wrap.audit import audit_dir, enabled, worker_running
from wrap.audit.alarms import clear, open_alarms


def status(last: int = 10) -> str:
    root = audit_dir()
    lines = [f"audit: {'on' if enabled() else 'off'}, directory {root}",
             f"worker: {'running' if root.exists() and worker_running(root) else 'not running'}",
             f"queued: {len(list((root / 'queue').glob('*.json'))) if (root / 'queue').is_dir() else 0}"]
    log = root / "audit.jsonl"
    if log.exists():
        records = [json.loads(line) for line in log.read_text().splitlines() if line.strip()]
        counts = {}
        for r in records:
            counts[r["verdict"]] = counts.get(r["verdict"], 0) + 1
        lines.append("outcomes: " + ", ".join(f"{v} {n}" for v, n in sorted(counts.items())))
        for r in records[-last:]:
            lines.append(f"  {r['time']}  {r['verdict']:12s} {r['id']}  {r['summary'][:100]}")
    alarms = open_alarms()
    lines.append(f"open alarms: {len(alarms)}")
    for name, summary, report in alarms:
        lines.append(f"  {name}: {summary} ({report})")
    return "\n".join(lines)


def main(argv) -> int:
    if not argv or argv[0] == "status":
        print(status())
        return 0
    if argv[0] == "clear" and len(argv) == 2:
        if clear(argv[1]):
            print(f"alarm {argv[1]} removed")
            return 0
        print(f"no alarm {argv[1]}", file=sys.stderr)
        return 1
    print("usage: python -m wrap.audit [status | clear ID]", file=sys.stderr)
    return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
