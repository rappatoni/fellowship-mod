#!/usr/bin/env python3
"""Run every tracked .fspy script with the recorder on (kernel/PLAN.md, 6.1).

    kernel/tools/record_scripts.py DIR [--jobs N] [--timeout S] [SCRIPT ...]

Each script runs as ``acdc --script FILE`` in its own process, with
ACDC_RECORD=DIR and ACDC_RECORD_SOURCE=FILE, so its attempts are recorded
under its own name.  What each run did (exit status, seconds) is appended
to DIR/scripts.jsonl.  A script that fails still contributes what it
recorded: refusals are part of the corpus.
"""
import argparse
import json
import os
import subprocess
import sys
import time
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
import reference  # noqa: E402


def tracked_scripts() -> list[str]:
    out = subprocess.run(["git", "ls-files", "*.fspy"], cwd=ROOT, capture_output=True,
                         text=True, check=True).stdout
    return sorted(line for line in out.splitlines() if line)


def run(script: str, directory: Path, timeout: float, extra_env: dict) -> dict:
    # the pinned reference build of this checkout, whatever ACDC_FSP says
    env = dict(os.environ, ACDC_RECORD=str(directory), ACDC_RECORD_SOURCE=script,
               ACDC_NO_RENDER="1", ACDC_NO_OPEN="1", **extra_env)
    started = time.perf_counter()
    try:
        done = subprocess.run([str(ROOT / ".venv/bin/acdc"), "--script", script, "--log-level", "WARNING"],
                              cwd=ROOT, env=env, capture_output=True, text=True, timeout=timeout)
        status = done.returncode
        tail = (done.stderr or done.stdout or "")[-400:]
    except subprocess.TimeoutExpired:
        status, tail = "timeout", ""
    return {"script": script, "status": status, "seconds": round(time.perf_counter() - started, 2),
            "tail": tail}


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("directory", type=Path)
    ap.add_argument("scripts", nargs="*")
    ap.add_argument("--jobs", type=int, default=max(1, (os.cpu_count() or 2) - 1))
    ap.add_argument("--timeout", type=float, default=600)
    reference.add_argument(ap)
    args = ap.parse_args()
    try:
        fsp, digest, is_reference = reference.resolve(args.fsp)
    except reference.NotTheReference as e:
        print(e, file=sys.stderr)
        return 1
    print(reference.describe(fsp, digest, is_reference), flush=True)
    args.directory.mkdir(parents=True, exist_ok=True)
    scripts = args.scripts or tracked_scripts()
    extra = {"ACDC_FSP": str(fsp)}
    log = args.directory / "scripts.jsonl"
    failed = 0
    with ThreadPoolExecutor(args.jobs) as pool, log.open("a", encoding="utf-8") as out:
        for result in pool.map(lambda s: run(s, args.directory.resolve(), args.timeout, extra), scripts):
            out.write(json.dumps(result) + "\n")
            out.flush()
            failed += result["status"] != 0
            print(f"{result['status']!s:>7} {result['seconds']:8.2f}s  {result['script']}", flush=True)
    print(f"{len(scripts)} script(s), {failed} not exiting 0; {reference.describe(fsp, digest, is_reference)}",
          flush=True)
    return 0


if __name__ == "__main__":
    sys.exit(main())
