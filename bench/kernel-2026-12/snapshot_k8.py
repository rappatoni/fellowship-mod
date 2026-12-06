#!/usr/bin/env python3
"""The final full snapshot of the k = 8 replay (tasks.org, aida-fsp-native-build).

    .venv/bin/python bench/kernel-2026-12/snapshot_k8.py [--runs 5]

Runs bench/perf-2026-11/scripts/replay_scale.py 8 with the reference build,
with the wrapper's defaults and with PX_FIX=1, and reads the time of its
largest reply (``machine quiet off.``, the full snapshot, about 8 MB).
Appends the summary to baselines-m0.org next to this file.
"""
import argparse
import os
import re
import statistics
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT / "kernel" / "tools"))
import reference  # noqa: E402

#: The pinned reference build of this checkout (kernel/reference-fsp.sha256);
#: refused if this checkout's binary is not it.
REFERENCE, _SHA, _ = reference.resolve()
LARGEST = re.compile(r"largest reply: '([^']*)' (\d+) chars ([\d.]+)s")


def run(config: str):
    env = dict(os.environ, FSP_TYPECHECK="0", FSP_MACHINE="1", ACDC_TIMEOUT="1200",
               PYTHONPATH=str(ROOT), ACDC_FSP=str(REFERENCE))
    if config == "pxfix":
        env["PX_FIX"] = "1"
    out = subprocess.run([str(ROOT / ".venv/bin/python"), "bench/perf-2026-11/scripts/replay_scale.py", "8"],
                         cwd=ROOT, env=env, capture_output=True, text=True, check=True).stdout
    command, chars, seconds = LARGEST.search(out).groups()
    return command, int(chars), float(seconds)


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--runs", type=int, default=5)
    args = ap.parse_args()
    lines = ["* Final full snapshot of the k = 8 replay (largest reply)", "",
             "| configuration | reply | characters | seconds, median (min - max) |", "|---|---|---|---|"]
    for config, title in (("default", "wrapper defaults"), ("pxfix", "PX_FIX=1")):
        results = [run(config) for _ in range(args.runs)]
        times = [r[2] for r in results]
        assert len({r[1] for r in results}) == 1
        lines.append(f"| {title} | `{results[0][0]}` | {results[0][1]} | {statistics.median(times):.2f} "
                     f"({min(times):.2f} - {max(times):.2f}) |")
        print(lines[-1], flush=True)
    with (HERE / "baselines-m0.org").open("a", encoding="utf-8") as f:
        f.write("\n" + "\n".join(lines) + "\n")
    return 0


if __name__ == "__main__":
    sys.exit(main())
