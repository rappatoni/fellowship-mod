"""M7's benchmark (kernel/PLAN.md section 8: "one proof step in the middle of the k = 8 replay",
302-636 µs round trip with Fellowship, target ≤ 20 µs, independent of term size).

    .venv/bin/python bench/kernel-2026-12/m7_bench.py OUT.jsonl [--ks 4 5 6 7 8] [--runs 5]

The fixture is November's (``bench/perf-2026-11/scripts/replay_scale.py``, ``doc(k)``): k
"double" steps, the issue term of ``P_k`` doubling with k.  The document is checked under
ACDC_BACKEND=kernel, the type check of the issue term replays it (ACDC_TYPECHECK_ROUTE=replay),
and the commands that replay sends to the backend are recorded.  Each run then sends them, in a
fresh process, to a fresh engine session (``aida_kernel.Session.request``, quiet as the replay
sends them), timing every command: the median of the first, middle and last tenth of the steps.
The pinned Fellowship independently replays the commands. Before discard, its term hash,
ordered goals, focus, messages and mode must match the measured engine session.
AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import argparse
import json
import os
import statistics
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


def record(k: int) -> dict:
    """The commands the type check's replay sends, with what precedes them in the session."""
    import logging
    logging.disable(logging.WARNING)
    os.environ["ACDC_BACKEND"] = "kernel"
    os.environ["ACDC_TYPECHECK_ROUTE"] = "replay"
    from wrap.backends.fellowship import FellowshipBackend
    from kernel.tools.reference import resolve
    from wrap.backends.kernel import KernelBackend
    from wrap.cli import setup_prover
    from wrap.service import Service
    from core.dc.typecheck import typecheck
    sent = []
    original = KernelBackend.request

    def request(self, command, **kw):
        out = original(self, command, **kw)
        sent.append((command, out))
        return out

    KernelBackend.request = request
    p = setup_prover()
    svc = Service.of(p)
    svc.check(doc(k))
    s = svc.session
    found = svc.issue_term(svc.target(f"issue :P{k}"), want_term=False)
    term = s.issue_term(found.issue)
    start = len(sent)
    typecheck(s, term, f"tc{k}", f"P{k}", False)
    replay = sent[start:]
    opened = next(i for i, (c, _) in enumerate(replay) if c.lstrip().startswith(("theorem", "antitheorem")))
    before = [c for c, _ in sent[:start]] + [c for c, _ in replay[:opened]]
    after = [c for c, _ in replay[opened:]]
    p.close()
    if after[-2:] != ["machine quiet off.", "discard theorem."]:
        raise ValueError("the recording did not expose a live proof before discard")
    after.pop()
    fsp, digest, _ = resolve()
    ref = FellowshipBackend(str(fsp), dict(os.environ, FSP_MACHINE="1"))
    try:
        for c in before + after:
            reply = ref.request(c)
        expected = ref.state_of(reply, command_for_error=after[-1])
    finally:
        ref.close()
    if not expected.get("proof-term-hash") or expected["mode"] not in ("subgoals", "success"):
        raise ValueError("Fellowship did not return a live proof")
    return {"k": k, "before": before, "replay": after, "expected": expected, "fsp_sha256": digest}


def one(path: str) -> dict:
    import aida_kernel
    from wrap.backends.fellowship import state_from_payload
    r = json.loads(Path(path).read_text())
    s = aida_kernel.Kernel().session()
    s.with_decls = False
    for c in r["before"]:
        s.request(c)
    times = []
    for c in r["replay"]:
        t = time.perf_counter()
        reply = s.request(c)
        times.append(time.perf_counter() - t)
    steps = [t for c, t in zip(r["replay"], times) if not c.lstrip().startswith(("machine", "theorem", "antitheorem", "qed", "discard"))]
    n = len(steps)
    tenth = max(n // 10, 1)
    mid = steps[n // 2 - tenth // 2: n // 2 - tenth // 2 + tenth]
    from wrap.backends.compare import compare, goals_of
    final = state_from_payload(reply)
    if compare(r["expected"], final):
        raise ValueError("live proof differs from Fellowship at k=" + str(r["k"]))
    return {"k": r["k"], "steps": n, "start_us": 1e6 * statistics.median(steps[:tenth]),
            "middle_us": 1e6 * statistics.median(mid), "end_us": 1e6 * statistics.median(steps[-tenth:]),
            "total_s": sum(times), "same_term": True, "open_sites": len(goals_of(final)),
            "term_hash": final["proof-term-hash"], "fsp_sha256": r["fsp_sha256"],
            "mode": final.get("mode")}


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("out", type=Path, nargs="?")
    ap.add_argument("--ks", type=int, nargs="+", default=[4, 5, 6, 7, 8])
    ap.add_argument("--runs", type=int, default=5)
    ap.add_argument("--record", type=int, help=argparse.SUPPRESS)
    ap.add_argument("--one", help=argparse.SUPPRESS)
    args = ap.parse_args(argv)
    if args.record is not None:
        print(json.dumps(record(args.record)))
        return 0
    if args.one:
        print(json.dumps(one(args.one)))
        return 0
    fixtures = args.out.parent / "m7-fixtures"
    fixtures.mkdir(parents=True, exist_ok=True)
    with args.out.open("a") as log:
        for k in args.ks:
            f = fixtures / f"replay-k{k}.json"
            if not f.exists() or "expected" not in json.loads(f.read_text()):
                done = subprocess.run([sys.executable, __file__, "--record", str(k)], stdout=subprocess.PIPE, text=True, check=True)
                f.write_text(done.stdout.strip().splitlines()[-1])
            for run in range(1, args.runs + 1):
                done = subprocess.run([sys.executable, __file__, "--one", str(f)], stdout=subprocess.PIPE,
                                      text=True, check=True)
                row = json.loads(done.stdout.strip().splitlines()[-1])
                row["run"] = run
                log.write(json.dumps(row) + "\n")
                log.flush()
                print(json.dumps(row), flush=True)
    return 0


if __name__ == "__main__":
    sys.exit(main())
