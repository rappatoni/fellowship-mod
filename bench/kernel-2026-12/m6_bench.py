"""M6's benchmark (kernel/PLAN.md section 8: "3,200 declarations", 89.6 s before, target ≤ 1 s).

    .venv/bin/python bench/kernel-2026-12/m6_bench.py OUT.jsonl [--runs 5]

The fixture: 3,200 separate commands, ``declare P0 : bool.`` … ``declare P1599 : bool.`` and
``declare r0 : (P0 -> P1).`` … ``declare r1599 : (P1599 -> P0).`` (the November figure's
fixture is not recorded; this one has the same count, every name its own command).  Rows, each
in a fresh process, RUNS of each:

- ``env``: the kernel's environment alone (``aida_kernel.Kernel().env().command`` per command,
  SPEC E.4), then ``declarations()`` once; equivalence: 3,200 declarations, in order.
- ``wrapper``: ``ProverWrapper.send_top_level`` per command under ACDC_BACKEND ``fellowship``,
  ``shadow`` and ``kernel``.  Until M7 Fellowship receives every command on every setting, so
  this row measures the wrapper with Fellowship plus the kernel's share; equivalence: the
  document's declarations are the same on every setting, and under shadow no difference is
  recorded.

AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import argparse
import json
import os
import subprocess
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))
N = 1600


def commands() -> list:
    return ([f"declare P{i} : bool." for i in range(N)]
            + [f"declare r{i} : (P{i} -> P{(i + 1) % N})." for i in range(N)])


def one_env() -> dict:
    import aida_kernel
    t = time.perf_counter()
    env = aida_kernel.Kernel().env("lk", False)
    for c in commands():
        env = env.command(c)
    building = time.perf_counter() - t
    t = time.perf_counter()
    decls = env.declarations()
    listing = time.perf_counter() - t
    return {"measure": "env", "commands": 2 * N, "seconds": building, "declarations_s": listing,
            "declarations": len(decls), "in_order": [d[0] for d in decls[:3]] == ["P0", "P1", "P2"]}


def one_wrapper(backend: str) -> dict:
    import logging
    logging.disable(logging.WARNING)
    os.environ["ACDC_BACKEND"] = backend
    from core.ac import kernel_tree
    from wrap.cli import setup_prover
    p = setup_prover()
    t = time.perf_counter()
    for c in commands():
        p.send_top_level(c)
    elapsed = time.perf_counter() - t
    view = sorted((n, getattr(d, "kind", ""), str(d)) for n, d in p.declarations.items())
    p.close()
    return {"measure": "wrapper", "backend": backend, "commands": 2 * N, "seconds": elapsed,
            "declarations": len(view), "view_hash": hash(tuple(view)) & 0xFFFFFFFF,
            "mismatches": len(kernel_tree.MISMATCHES)}


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("out", type=Path, nargs="?")
    ap.add_argument("--runs", type=int, default=5)
    ap.add_argument("--one", nargs="+", help=argparse.SUPPRESS)
    args = ap.parse_args(argv)
    if args.one:
        row = one_env() if args.one[0] == "env" else one_wrapper(args.one[1])
        print(json.dumps(row))
        return 0
    jobs = [("env",), ("wrapper", "fellowship"), ("wrapper", "shadow"), ("wrapper", "kernel")]
    with args.out.open("a") as log:
        for run in range(1, args.runs + 1):
            for job in jobs:
                done = subprocess.run([sys.executable, __file__, "--one", *job], capture_output=True, text=True,
                                      env=dict(os.environ, PYTHONHASHSEED="0"))
                line = done.stdout.strip().splitlines()[-1] if done.stdout.strip() else ""
                try:
                    row = json.loads(line)
                except json.JSONDecodeError:
                    row = {"job": job, "error": (done.stderr or done.stdout)[-400:]}
                row["run"] = run
                log.write(json.dumps(row) + "\n")
                log.flush()
                print(json.dumps(row)[:200], flush=True)
    return 0


if __name__ == "__main__":
    sys.exit(main())
