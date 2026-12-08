"""Plan item 34 (c)'s benchmark: the kernel backend hands the wrapper the term as a tree
(kernel/PLAN.md 4.4, ``proof-term-tree``) instead of its printing, read again on every step.

    .venv/bin/python bench/kernel-2026-12/m9_tree_bench.py OUT.jsonl [--ks 5 6 7] [--runs 5]

The fixture is M7's doubled-chain document (``m7_bench.doc(k)``), checked through the service
under ACDC_BACKEND=kernel with the replay type check, and timed.  Each run checks it in two
fresh processes, in alternating order: ``tree`` as shipped, and ``printed`` with the tree
withheld (``ProverWrapper._attach_term_tree`` a no-op), so that ``Argument`` reads the printed
term as before.  Both must register the same arguments with the same terms
(``kernel_tree.shape``: classes and fields, exactly).  AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import argparse
import json
import statistics
import subprocess
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))


def one(k: int, mode: str) -> dict:
    import logging
    import os
    logging.disable(logging.WARNING)
    os.environ["ACDC_BACKEND"] = "kernel"
    os.environ["ACDC_TYPECHECK_ROUTE"] = "replay"
    from m7_bench import doc
    from wrap.cli import setup_prover
    from wrap.prover import ProverWrapper
    from wrap.service import Service
    if mode == "printed":
        ProverWrapper._attach_term_tree = lambda self, state: None
    p = setup_prover()
    try:
        start = time.perf_counter()
        Service.of(p).check(doc(k))
        seconds = time.perf_counter() - start
        from core.ac.kernel_tree import shape
        terms = sorted((name, repr(shape(a.body))) for name, a in p.arguments.items())
    finally:
        p.close()
    import hashlib
    return {"k": k, "mode": mode, "seconds": seconds, "arguments": len(terms),
            "terms_sha256": hashlib.sha256(json.dumps(terms).encode()).hexdigest()}


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("out", type=Path)
    ap.add_argument("--ks", type=int, nargs="+", default=[5, 6, 7])
    ap.add_argument("--runs", type=int, default=5)
    ap.add_argument("--one", nargs=2, metavar=("K", "MODE"), help=argparse.SUPPRESS)
    args = ap.parse_args(argv)
    if args.one:
        print(json.dumps(one(int(args.one[0]), args.one[1])))
        return 0
    rows = []
    with args.out.open("w") as out:
        for k in args.ks:
            for run in range(args.runs):
                order = ("tree", "printed") if run % 2 == 0 else ("printed", "tree")
                for mode in order:
                    done = subprocess.run([sys.executable, __file__, str(args.out), "--one", str(k), mode],
                                          capture_output=True, text=True, check=True, cwd=Path(__file__).parent)
                    row = json.loads(done.stdout.strip().splitlines()[-1]) | {"run": run}
                    out.write(json.dumps(row) + "\n")
                    out.flush()
                    rows.append(row)
    ok = True
    for k in args.ks:
        hashes = {r["terms_sha256"] for r in rows if r["k"] == k}
        ok &= len(hashes) == 1
        line = [f"k={k}"]
        for mode in ("tree", "printed"):
            s = [r["seconds"] for r in rows if r["k"] == k and r["mode"] == mode]
            line.append(f"{mode} {statistics.median(s):.3f} ({min(s):.3f}-{max(s):.3f}) s")
        print("  ".join(line), "same terms" if len(hashes) == 1 else "TERMS DIFFER")
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
