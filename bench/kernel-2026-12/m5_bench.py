"""M5's benchmarks (kernel/PLAN.md section 8, first table), on one machine (the Mac Mini).

    .venv/bin/python bench/kernel-2026-12/m5_bench.py OUT.jsonl [--runs 5] [--ks 4,5,6,7,8,9]

Every measurement runs in a fresh process; RUNS of each.  Rows (one JSON line each):

- ``typecheck``: the issue term of P_k in replay_scale.py's document (k "double" steps, the
  term doubling with k; bench/perf-2026-11/scripts/replay_scale.py), type-checked by
  ``core.dc.typecheck.typecheck`` on the route ``replay`` (on the Fellowship backend) and
  ``direct`` (the kernel, on the kernel backend; the backends are set since the cut-over).  Total time; for ``direct`` also the certificate's construction (enrichment,
  printing, the kernel's syntax) and the kernel's call (``aida_kernel.check_direct``) apart.
  Equivalence: both routes accept, the direct route with the verdict and number of sites
  recorded; the term's node count is the same on both.
- ``doubled-chain``: the k = 9 certificate of the benchmark term
  (bench/kernel-2026-12/doubled-chain-k9.cert.gz: Fellowship's term, 44,969 nodes in the sent
  term, 2,045 sites) checked by ``aida_kernel.check_certificate`` in process, and by
  ``aida-kernel check --timing`` (the command-line checker, time inside the process).
- ``declarations``: one direct check of a one-step proof whose certificate declares 3,200
  names (1,600 propositions and 1,600 axioms): the kernel builds the signature on every call
  (plan item 23).

AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import argparse
import gzip
import json
import os
import subprocess
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))


def doc(k: int) -> str:
    lines = ["lk.", "declare " + ", ".join(f"P{i}" for i in range(k + 1)) + " : bool."]
    for i in range(1, k + 1):
        for a in range(2):
            lines.append(f"declare r{i}_{a} : (P{i-1} -> P{i}).")
    lines += ["argument a0 : (P0).", "by default.", "dixi."]
    for i in range(1, k + 1):
        for a in range(2):
            lines += [f"argument a{i}_{a} : (P{i}).", f"cut (P{i-1} -> P{i}) th.", f"axiom r{i}_{a}.",
                      "elim.", "next.", "moxia.", "dixi."]   # the refutation goal (D-11)
    return "\n".join(lines) + "\n"


def size(n) -> int:
    count, stack = 0, [n]
    while stack:
        x = stack.pop()
        count += 1
        for v in (vars(x).values() if hasattr(x, "__dict__") else []):
            if hasattr(v, "__dict__") and type(v).__module__.startswith("core.ac"):
                stack.append(v)
    return count


def one_typecheck(route: str, k: int) -> dict:
    import logging
    logging.disable(logging.WARNING)
    os.environ["ACDC_TYPECHECK_ROUTE"] = route
    # the replay on Fellowship, the direct check on the kernel, whatever the defaults (M9)
    os.environ["ACDC_BACKEND"] = "fellowship" if route == "replay" else "kernel"
    os.environ["FSP_TYPECHECK"] = "0"            # the document's own checks off; we time one
    from wrap.cli import setup_prover
    from wrap.service import Service
    import core.dc.typecheck as tc

    p = setup_prover()
    svc = Service.of(p)
    svc.check(doc(k))
    s = svc.session
    found = svc.issue_term(svc.target(f"issue :P{k}"), want_term=False)
    term = s.issue_term(found.issue)
    row = {"measure": "typecheck", "route": route, "k": k, "nodes": size(term)}
    if route == "direct":
        import aida_kernel
        parts = {"certificate": 0.0, "kernel": 0.0}
        real_cert, real_check = tc.direct_certificate, aida_kernel.check_direct

        def timed_cert(*a, **kw):
            t = time.perf_counter()
            out = real_cert(*a, **kw)
            parts["certificate"] += time.perf_counter() - t
            return out

        def timed_check(text):
            t = time.perf_counter()
            out = real_check(text)
            parts["kernel"] += time.perf_counter() - t
            row["verdict"], row["sites"], row["certificate_bytes"] = out[0], len(out[1]), len(text)
            return out

        tc.direct_certificate, aida_kernel.check_direct = timed_cert, timed_check
    t = time.perf_counter()
    tc.typecheck(s, term, f"tc{k}", f"P{k}", False)
    row["total_s"] = time.perf_counter() - t
    if route == "direct":
        row.update({f"{k2}_s": v for k2, v in parts.items()})
    p.close()
    return row


def one_doubled_chain() -> dict:
    import aida_kernel
    text = gzip.open(ROOT / "bench/kernel-2026-12/doubled-chain-k9.cert.gz", "rt").read()
    t = time.perf_counter()
    report = aida_kernel.check_certificate(text)
    row = {"measure": "doubled-chain", "binding_s": time.perf_counter() - t, "report": report[:80]}
    cert = Path("/tmp/m5-doubled-chain-k9.cert")
    cert.write_text(text)
    out = subprocess.run([str(ROOT / "kernel/target/release/aida-kernel"), "check", "--recorded", "--timing", "1",
                          str(cert)], capture_output=True, text=True)
    row["cli"] = out.stdout.strip()[-120:]
    if "(us: " in out.stdout:
        row["cli_s"] = int(out.stdout.split("(us: ")[1].split(")")[0].split(",")[0]) / 1e6
    return row


def one_declarations() -> dict:
    import aida_kernel
    n = 1600
    lines = ["aida-certificate 1", "id declarations", "logic lk full",
             "declare " + ", ".join(f"P{i}" for i in range(n)) + " : bool."]
    lines += [f"declare r{i} : (P{i} -> P{i + 1})." for i in range(n - 1)] + ["declare a0 : (P0)."]
    lines += ["statement theorem t : (P1).", "side proof", "term-origin caller",
              "term ;:k:P1.<r0:P0->P1:a0*k>"]
    text = "\n".join(lines) + "\n"
    t = time.perf_counter()
    verdict, _ = aida_kernel.check_direct(text)
    return {"measure": "declarations", "declarations": 2 * n, "kernel_s": time.perf_counter() - t, "verdict": verdict}


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("out", type=Path, nargs="?")
    ap.add_argument("--runs", type=int, default=5)
    ap.add_argument("--ks", default="4,5,6,7,8,9")
    ap.add_argument("--one", nargs="+", help=argparse.SUPPRESS)
    args = ap.parse_args(argv)
    if args.one:
        kind = args.one[0]
        row = (one_typecheck(args.one[1], int(args.one[2])) if kind == "typecheck" else
               one_doubled_chain() if kind == "doubled-chain" else one_declarations())
        print(json.dumps(row))
        return 0
    jobs = [("doubled-chain",), ("declarations",)]
    jobs += [("typecheck", route, k) for k in map(int, args.ks.split(",")) for route in ("direct", "replay")]
    with args.out.open("a") as log:
        for run in range(1, args.runs + 1):
            for job in jobs:
                done = subprocess.run([sys.executable, __file__, "--one", *map(str, job)], capture_output=True,
                                      text=True, env=dict(os.environ, ACDC_TIMEOUT="1200"))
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
