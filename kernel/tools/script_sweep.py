"""Every tracked .fspy script under both backends (kernel/PLAN.md M7: "all scripts pass under
ACDC_BACKEND=kernel").

    .venv/bin/python kernel/tools/script_sweep.py OUT.jsonl [--jobs N] [--timeout S] [SCRIPT ...]

Each script runs as ``acdc --script FILE`` twice, in its own process, once with
``--backend fellowship`` and once with ``--backend kernel`` (no rendering, no viewer).  The exit
statuses and the printed output are compared; the output with the timings, the process numbers
and the temporary paths taken out.  A row per script: both statuses, whether the outputs are the
same, and the first lines where they differ.
AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import argparse
import difflib
import json
import os
import re
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

_NOISE = [
    (re.compile(r"\d+(\.\d+)?\s*(ms|s|µs|us)\b"), "<time>"),
    (re.compile(r"/(private/)?(var|tmp)/[^\s'\"]+"), "<tmp>"),
    (re.compile(r"0x[0-9a-f]+"), "<addr>"),
    (re.compile(r"\bpid \d+"), "pid <n>"),
]


def normal(text: str) -> list:
    out = []
    for line in text.splitlines():
        for pattern, repl in _NOISE:
            line = pattern.sub(repl, line)
        out.append(line.rstrip())
    return out


def tracked() -> list:
    listed = subprocess.run(["git", "ls-files", "*.fspy"], cwd=ROOT, capture_output=True, text=True).stdout
    return sorted(line for line in listed.splitlines() if line)


def run(script: str, backend: str, timeout: float) -> dict:
    env = dict(os.environ, ACDC_NO_RENDER="1", ACDC_NO_OPEN="1", ACDC_BACKEND=backend)
    try:
        done = subprocess.run([str(ROOT / ".venv/bin/acdc"), "--script", script, "--backend", backend,
                               "--log-level", "WARNING"], cwd=ROOT, env=env, capture_output=True, text=True,
                              timeout=timeout)
        return {"status": done.returncode, "out": normal(done.stdout), "err": normal(done.stderr)}
    except subprocess.TimeoutExpired:
        return {"status": "timeout", "out": [], "err": []}


def compare(script: str, timeout: float) -> dict:
    f, k = run(script, "fellowship", timeout), run(script, "kernel", timeout)
    same = f["status"] == k["status"] and f["out"] == k["out"]
    diff = [] if same else list(difflib.unified_diff(f["out"], k["out"], "fellowship", "kernel", n=1, lineterm=""))[:40]
    err = [] if f["err"] == k["err"] else list(difflib.unified_diff(f["err"], k["err"], "fellowship", "kernel",
                                                                     n=0, lineterm=""))[:20]
    return {"script": script, "fellowship": f["status"], "kernel": k["status"], "same_output": f["out"] == k["out"],
            "same": same, "diff": diff, "stderr_diff": err}


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("out", type=Path)
    ap.add_argument("scripts", nargs="*")
    ap.add_argument("--jobs", type=int, default=max(1, (os.cpu_count() or 2) - 2))
    ap.add_argument("--timeout", type=float, default=900)
    args = ap.parse_args(argv)
    scripts = args.scripts or tracked()
    same = 0
    with args.out.open("w") as log, ThreadPoolExecutor(args.jobs) as pool:
        for row in pool.map(lambda s: compare(s, args.timeout), scripts):
            log.write(json.dumps(row) + "\n")
            log.flush()
            same += row["same"]
            if not row["same"]:
                print(f"DIFFERENT {row['script']}: status {row['fellowship']} / {row['kernel']}", flush=True)
    print(f"{len(scripts)} scripts: {same} the same under both backends, {len(scripts) - same} different")
    return 0 if same == len(scripts) else 1


if __name__ == "__main__":
    sys.exit(main())
