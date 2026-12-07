"""The type check's two routes on every statement of the loadable lk scripts (gate G4: "the
direct route reports the same refusals as the replay on the statements rejected by both in
the stage-2 evidence of aida-shared-subarguments", which compared the expanded and the
per-definition check on the 215 statements of the then 47 loadable lk scripts).

    .venv/bin/python kernel/tools/typecheck_sweep.py OUT.jsonl [--jobs 8] [--timeout 300]

For every tracked ``.fspy`` script, in a process of its own: run it as the stage-2 sweep did
(``tests/test_share.py``: ``execute_script(strict=False, stop_on_error=False)``, then
``discard theorem.``); if its document is in lk, unfold every statement of its graph
(``core/dc/unfold.unfold``) and type-check the term on the replay route and on the direct
route (``core/dc/typecheck``), recording each verdict with its reason (Fellowship's message
as its code, ``core/ac/fellowship_codes.py``; the kernel's verdict).  One JSON line per
statement, or per script that did not load or is not in lk.  AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import argparse
import concurrent.futures
import json
import subprocess
import sys
import warnings
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))


def sweep_script(script: str) -> list:
    import logging
    logging.disable(logging.WARNING)
    from core.dc.typecheck import TypeCheckFailed, _reason, _typecheck_direct, _typecheck_replay
    from core.dc.unfold import unfold
    from wrap.cli import execute_script, setup_prover

    prover = setup_prover()
    rows = []
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            execute_script(prover, str(ROOT / script), strict=False, stop_on_error=False, isolate=False,
                           render_files=False, stop_marker=False)
        try:
            prover.send_command("discard theorem.")
        except Exception:
            pass
        if prover.doc.logic != "lk":
            return [{"script": script, "skipped": f"logic {prover.doc.logic}"}]
        doc = prover.graph
        for statement in doc.statements():
            prop, anti = doc.nodes[statement[0]], statement[1] == "context"
            row = {"script": script, "statement": prop, "side": statement[1]}
            try:
                term = unfold(doc, statement)
            except Exception as e:
                rows.append(dict(row, unfold=f"{type(e).__name__}: {e}"[:200]))
                continue
            for route, check in (("replay", _typecheck_replay), ("direct", _typecheck_direct)):
                try:
                    check(prover, term, "sweep", prop, anti)
                    row[route] = "accepted"
                except TypeCheckFailed as e:
                    row[route] = f"refused {_reason(e)}"
                    row[f"{route}_message"] = str(e)[:300]
            rows.append(row)
    finally:
        prover.close()
    return rows or [{"script": script, "skipped": "no statement"}]


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("out", type=Path, nargs="?")
    ap.add_argument("--jobs", type=int, default=8)
    ap.add_argument("--timeout", type=int, default=300)
    ap.add_argument("--one", help=argparse.SUPPRESS)
    args = ap.parse_args(argv)
    if args.one:
        for row in sweep_script(args.one):
            print(json.dumps(row))
        return 0
    scripts = subprocess.run(["git", "ls-files", "*.fspy"], cwd=ROOT, capture_output=True, text=True).stdout.split()

    def one(script):
        try:
            done = subprocess.run([sys.executable, __file__, "--one", script], capture_output=True, text=True,
                                  timeout=args.timeout, cwd=ROOT)
        except subprocess.TimeoutExpired:
            return [{"script": script, "skipped": f"timeout {args.timeout} s"}]
        rows = [json.loads(ln) for ln in done.stdout.splitlines() if ln.startswith("{")]
        return rows or [{"script": script, "skipped": "did not load: " + (done.stderr or "")[-200:]}]

    with args.out.open("w") as log, concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
        for rows in pool.map(one, scripts):
            for row in rows:
                log.write(json.dumps(row) + "\n")
    rows = [json.loads(ln) for ln in args.out.read_text().splitlines()]
    checked = [r for r in rows if "replay" in r]
    both_refuse = [r for r in checked if r["replay"].startswith("refused") and r["direct"].startswith("refused")]
    differ = [r for r in checked if r["replay"].split()[0] != r["direct"].split()[0]]
    same_reason = [r for r in both_refuse if r["replay"] == r["direct"]]
    print(f"{len(scripts)} scripts; {len({r['script'] for r in checked})} lk scripts with statements; "
          f"{len(checked)} statements: {sum(r['replay'] == 'accepted' == r['direct'] for r in checked)} accepted by both, "
          f"{len(both_refuse)} refused by both ({len(same_reason)} with the same code), {len(differ)} differ")
    return 0


if __name__ == "__main__":
    sys.exit(main())
