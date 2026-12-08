"""The audit's issue hook: one GitHub issue per divergence report.

AI-written (Claude Opus 5.5), 2026-12-08; tasks.org aida-audit-architecture.
Off unless ``ACDC_AUDIT_ISSUES=github`` (decided by the author 2026-12-08;
the repository is ``ACDC_AUDIT_REPO``, default rappatoni/fellowship-mod,
and it is public).  The issue's body is the check's *public body* only; a
check without one never gets an issue.  One issue per report: its URL is
kept in the report (``issue.url``), and an existing issue that names the
report's id is reused.  Uses the ``gh`` command line; a failure is logged
in ``worker.log`` and never stops the worker.

One-time steps for the author: enable issues on the repository, create the
label ``audit-divergence``, authenticate ``gh``, set the variable.
"""

import os
import subprocess
import time
from pathlib import Path

LABEL = "audit-divergence"


def _log(report: Path, line: str) -> None:
    with open(report.parent.parent / "worker.log", "a") as fh:
        fh.write(time.strftime("%Y-%m-%d %H:%M:%S ") + "issue: " + line + "\n")


def offer(report: Path, name: str, kind: str, outcome) -> None:
    if os.environ.get("ACDC_AUDIT_ISSUES", "off").lower() != "github":
        return
    if outcome.public_body is None:
        _log(report, f"{name}: the {kind} check gives no public body; no issue")
        return
    if (report / "issue.url").exists():
        return
    repo = os.environ.get("ACDC_AUDIT_REPO", "rappatoni/fellowship-mod")
    try:
        found = subprocess.run(
            ["gh", "issue", "list", "--repo", repo, "--label", LABEL, "--state", "all",
             "--search", name, "--json", "url", "--jq", ".[0].url"],
            capture_output=True, text=True, timeout=60)
        url = found.stdout.strip() if found.returncode == 0 else ""
        if not url:
            created = subprocess.run(
                ["gh", "issue", "create", "--repo", repo, "--label", LABEL,
                 "--title", f"Audit divergence: {name}",
                 "--body", f"{outcome.summary}\n\nAudit id: `{name}`\n\n{outcome.public_body}"],
                capture_output=True, text=True, timeout=60)
            if created.returncode != 0:
                _log(report, f"{name}: gh issue create failed ({created.returncode}): "
                             f"{created.stderr.strip()[:300]}")
                return
            url = created.stdout.strip().splitlines()[-1] if created.stdout.strip() else ""
        (report / "issue.url").write_text(url + "\n")
        _log(report, f"{name}: {url}")
    except (OSError, subprocess.TimeoutExpired) as e:
        _log(report, f"{name}: {type(e).__name__}: {e}")
