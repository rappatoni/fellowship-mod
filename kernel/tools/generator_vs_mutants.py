"""The generator against wrong checkers (G3 review, condition 2): for the unchanged checker and
for each named wrong checker of the reviewer's `hand_mutants.py`, build it in a scratch copy
and count the generator's disagreements on the same seeds.

    generator_vs_mutants.py COPY [--start 500000] [--count 3000] [--jobs 8] NAME ... | all

COPY is a `git archive` of the tree under test (its `kernel/tools/gen_fuzz.py` and its
sources are used; the checkout's pinned Fellowship is used through `--fsp`).  The wrong
checkers are read, as text replacements, from
`kernel/reviews/G3-review-checks/hand_mutants.py` (its `FRESH1` and `MUT` only; the script
itself is not run).  Prints one line per checker.  AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import argparse
import ast
import os
import re
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def wrong_checkers() -> dict:
    tree = ast.parse((ROOT / "kernel/reviews/G3-review-checks/hand_mutants.py").read_text())
    keep = [n for n in tree.body if isinstance(n, ast.Assign) and
            any(isinstance(t, ast.Name) and t.id in ("FRESH1", "MUT") for t in n.targets)]
    scope: dict = {}
    exec(compile(ast.Module(body=keep, type_ignores=[]), "hand_mutants.py", "exec"), scope)
    return {name: (f, old, new) for name, f, old, new in scope["MUT"]}


def mutation_kind(line: str):
    """The mutation kind of a disagreement line `seed N (FAMILY, KIND): ...` (KIND may hold
    parentheses)."""
    m = re.match(r"seed \d+ \(", line)
    if not m:
        return None
    depth, i = 1, m.end()
    while i < len(line) and depth:
        depth += {"(": 1, ")": -1}.get(line[i], 0)
        i += 1
    return line[m.end():i - 1].rsplit(", ", 1)[-1]


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("copy", type=Path)
    ap.add_argument("names", nargs="+")
    ap.add_argument("--start", type=int, default=500000)
    ap.add_argument("--count", type=int, default=3000)
    ap.add_argument("--jobs", type=int, default=8)
    args = ap.parse_args(argv)
    copy = args.copy.resolve()
    src = copy / "kernel/crates/aida-kernel/src"
    table = wrong_checkers()
    names = list(table) if args.names == ["all"] else args.names
    env = dict(os.environ, PATH=os.path.expanduser("~/.cargo/bin") + ":" + os.environ["PATH"])
    fsp = ROOT / "wrap/fellowship/fsp"
    for name in ["unchanged"] + names:
        saved = None
        if name != "unchanged":
            f, old, new = table[name]
            saved = (src / f, (src / f).read_text())
            if saved[1].count(old) != 1:
                print(f"{name}: the replacement does not apply", flush=True)
                continue
            saved[0].write_text(saved[1].replace(old, new))
        try:
            b = subprocess.run(["cargo", "build", "--release", "-q"], cwd=copy / "kernel", env=env,
                               capture_output=True, text=True)
            if b.returncode:
                print(f"{name}: build failed {b.stderr[-300:]}", flush=True)
                continue
            g = subprocess.run([sys.executable, "kernel/tools/gen_fuzz.py", "kernel/target/release/aida-kernel",
                                "--start", str(args.start), "--count", str(args.count), "--jobs", str(args.jobs),
                                "--failures", str(copy / f"fail-{name}"), "--fsp", str(fsp)],
                               cwd=copy, env=env, capture_output=True, text=True)
            last = [ln for ln in g.stdout.splitlines() if "disagreement(s)" in ln]
            kinds = sorted({k for ln in g.stdout.splitlines() if (k := mutation_kind(ln))})
            print(f"{name}: {last[0] if last else 'did not finish ' + g.stderr[-200:]}"
                  + (f"; mutation kinds of the disagreeing seeds: {', '.join(kinds)}" if kinds else ""), flush=True)
        finally:
            if saved:
                saved[0].write_text(saved[1])
    return 0


if __name__ == "__main__":
    sys.exit(main())
