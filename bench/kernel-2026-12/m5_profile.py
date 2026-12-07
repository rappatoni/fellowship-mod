"""Where the time of `label` and `evaluate` goes after M5 (kernel/PLAN.md section 8: "after M5 a
profile of label and evaluate on the benchmark documents is recorded, so that what remains
in Python is known").

    .venv/bin/python bench/kernel-2026-12/m5_profile.py OUT.json DOC.fspy ...

For each document (the IRIS documents of bench/perf-2026-11: the four court documents and the
combined one) and each type-check route (``replay``, ``direct``): a fresh session runs the
document command by command in one document (``wrap.interpreter.Interpreter``, as
``Service.check`` does), every analysis command (``graph``, ``label``, ``evaluate``) under
cProfile; an analysis command that is refused stops the run.  Recorded per command: the time, the time by
area (the functions' own time, attributed to the first matching file pattern of ``AREAS``),
and the 25 functions with the largest cumulative time.  Each (document, route) runs in a
fresh process.  AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import cProfile
import json
import os
import pstats
import subprocess
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))

ANALYSIS = ("graph ", "label ", "evaluate ")

#: (area, substrings of the file path or function name); the first that matches.
AREAS = [
    ("type check: the kernel (aida_kernel)", ("aida_kernel", "check_direct")),
    ("type check: building the certificate", ("kernel_syntax.py", "typecheck.py")),
    ("type check: instructions and replay", ("instructions.py", "argument.py")),
    ("Fellowship I/O (pexpect, pipes)", ("pexpect", "ptyprocess", "selectors.py", "prover.py", "backends/")),
    ("parsing (Lark)", ("lark/", "syntax.py")),
    ("enrichment", ("enrich.py",)),
    ("unfolding and sharing", ("unfold.py", "share.py", "debate_graph.py")),
    ("deep copies", ("copy.py",)),
    ("labelling (adf-bdd, solver)", ("adf", "solver", "subprocess.py", "labelled.py", "label")),
    ("evaluation", ("evaluat", "normal")),
    ("presentation and rendering", ("pres/", "render", "goal_display", "messages")),
    ("propositions", ("prop.py", "prop_render.py", "derived.py", "referents.py")),
]


#: Functions whose cumulative time is recorded per command: (label, file, function).  They are
#: called one inside another only where noted, so their times are mostly disjoint.
KEYS = [
    ("the ADF solver process (adf-bdd)", "oracle.py", "run_adf_bdd"),
    ("type check (typecheck, inside the commands below)", "typecheck.py", "typecheck"),
    ("Lark parsing", "syntax.py", "_parse_lark"),
    ("unfolding", "unfold.py", "unfold"),
    ("deep copies", "copy.py", "deepcopy"),
    ("enrichment", "enrich.py", "visit"),
]


def area_of(filename: str, function: str) -> str:
    key = f"{filename}:{function}"
    for area, patterns in AREAS:
        if any(p in key for p in patterns):
            return area
    return "other"


def profile_document(doc: Path, route: str) -> dict:
    import logging
    logging.disable(logging.WARNING)
    os.environ["ACDC_TYPECHECK_ROUTE"] = route
    from wrap.cli import setup_prover
    from wrap.interpreter import Interpreter
    from wrap.syntax import parse_units

    p = setup_prover()
    p.new_document()
    interpreter = Interpreter(p)          # one document, command by command (as Service.check)
    out = {"document": doc.name, "route": route, "setup_s": 0.0, "commands": []}
    for item in parse_units(doc.read_text()):
        line = getattr(item, "text", "")
        if not line.startswith(ANALYSIS):
            t = time.perf_counter()
            interpreter.execute(item)
            out["setup_s"] += time.perf_counter() - t
            continue
        profiler = cProfile.Profile()
        t = time.perf_counter()
        profiler.enable()
        outcome = interpreter.execute(item)
        profiler.disable()
        elapsed = time.perf_counter() - t
        if outcome.status in ("refused", "error", "fatal"):
            raise RuntimeError(f"{line}: {outcome.status}: {outcome.message}")
        stats = pstats.Stats(profiler)
        areas: dict = {}
        for (filename, _line, function), (_cc, _nc, tt, _ct, _callers) in stats.stats.items():
            a = area_of(filename, function)
            areas[a] = areas.get(a, 0.0) + tt
        keys = {label: sum(ct for (f, _l, fn), (_cc, _nc, _tt, ct, _c) in stats.stats.items()
                           if f.endswith(file) and fn == function)
                for label, file, function in KEYS}
        top = sorted(stats.stats.items(), key=lambda kv: -kv[1][3])[:25]
        out["commands"].append({
            "command": line, "seconds": elapsed,
            "areas": dict(sorted(areas.items(), key=lambda kv: -kv[1])),
            "key_functions": keys,
            "top_cumulative": [{"function": f"{Path(f).name}:{ln}:{fn}", "cumulative_s": ct, "own_s": tt, "calls": nc}
                               for (f, ln, fn), (_cc, nc, tt, ct, _c) in top],
        })
    p.close()
    return out


def main(argv=None) -> int:
    args = sys.argv[1:] if argv is None else argv
    if args and args[0] == "--one":
        print(json.dumps(profile_document(Path(args[1]), args[2])))
        return 0
    out, docs = Path(args[0]), [Path(a) for a in args[1:]]
    results = []
    for doc in docs:
        for route in ("replay", "direct"):
            done = subprocess.run([sys.executable, __file__, "--one", str(doc), route], capture_output=True, text=True)
            try:
                row = json.loads(done.stdout.strip().splitlines()[-1])
            except (IndexError, json.JSONDecodeError):
                row = {"document": doc.name, "route": route, "error": (done.stderr or done.stdout)[-600:]}
            results.append(row)
            total = sum(c["seconds"] for c in row.get("commands", []))
            print(f"{doc.name} {route}: {len(row.get('commands', []))} command(s), {total:.2f} s"
                  + (f" ERROR {row['error'][-200:]}" if "error" in row else ""), flush=True)
    out.write_text(json.dumps(results, indent=1))
    return 0


if __name__ == "__main__":
    sys.exit(main())
