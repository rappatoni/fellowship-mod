"""Growth of the text route: `aida-kernel check` on generated certificates (G2 review,
condition 3; plan item 20).

    check_text_growth.py KERNEL_BIN [--sizes 5000,10000,20000,40000] [--runs 5] [--tolerance 0.25]

The four shapes of the reviewer's `kernel/reviews/G2-review-checks/growth_text.py`, each a
closed proof the kernel must accept as strict:

- `lam`: a chain of `λ` against `A -> ... -> A`, n hypotheses in scope;
- `cut`: n nested cuts, n conclusions in scope;
- `fo`: a chain of first-order `λ` against `forall x1:N, ..., forall xn:N, P x1`, n instances;
- `app`: `a*a*...*a*k` refuting `A -> ... -> A`, a long `*`.

The time is measured inside the process (`aida-kernel check --timing RUNS`: parse, read,
check and compare, from the text in memory, a fresh store each run), so the process's start
is not counted; one unmeasured run of the largest `lam` certificate warms the machine up
first.  For each shape the median time per node at each size must lie within the
tolerance of the median of those medians.  Exit status 0 when every shape does.
AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import argparse
import statistics
import subprocess
import sys
import tempfile
from pathlib import Path


def cert(folder: Path, name, decls, stmt, side, term) -> Path:
    path = folder / f"{name}.cert"
    path.write_text("\n".join(["aida-certificate 1", f"id {name}", "logic lk full", *decls,
                               f"statement {stmt}", f"side {side}", f"term {term}",
                               "verdict accepted strict"]) + "\n")
    return path


def lam_chain(folder, n):
    term = "".join(f"\\x{i}:A." for i in range(1, n)) + f"\\x{n}:A.x1"
    return cert(folder, f"lam-{n}", ["declare A : bool."], "theorem t : (" + "A -> " * n + "A).",
                "proof", term), n + 1


def cut_chain(folder, n):
    t = "a"
    for i in range(n, 0, -1):
        t = f";:k{i}:A.<{t}:A:k{i}>"
    t = "\\h:A." + t           # keeps the outer cut from reading as a statement wrapper
    return cert(folder, f"cut-{n}", ["declare A : bool.", "declare a : (A)."], "theorem t : (A -> A).",
                "proof", t), 2 * n + 2


def fo_chain(folder, n):
    stmt = "theorem t : (" + "".join(f"forall x{i}:N, " for i in range(1, n + 1)) + "P [x1])."
    t = "".join(f"\\y{i}:N." for i in range(1, n + 1)) + ";:k:P y1.<ax:forall y:N,P y:y1*k>"
    return cert(folder, f"fo-{n}", ["declare N : type.", "declare P : N -> bool.",
                                    "declare ax : (forall y:N, P [y])."], stmt, "proof", t), n + 4


def app_chain(folder, n):
    t = "\\h:" + "A->" * n + "A" + ".;:k:A.<h:" + "A->" * n + "A:" + "a*" * n + "k>"
    return cert(folder, f"app-{n}", ["declare A : bool.", "declare a : (A)."],
                "theorem t : ((" + "A -> " * n + "A) -> A).", "proof", t), 2 * n + 4


SHAPES = {"lam": lam_chain, "cut": cut_chain, "fo": fo_chain, "app": app_chain}


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("binary")
    ap.add_argument("--sizes", default="5000,10000,20000,40000")
    ap.add_argument("--runs", type=int, default=5)
    ap.add_argument("--tolerance", type=float, default=0.25)
    args = ap.parse_args(argv)
    sizes = [int(s) for s in args.sizes.split(",")]
    ok = True
    with tempfile.TemporaryDirectory() as tmp:
        folder = Path(tmp)
        # warm-up, not measured: the first process after a build ran cold (G3 evidence)
        warm, _ = lam_chain(folder, max(sizes))
        subprocess.run([args.binary, "check", "--timing", "3", str(warm)], capture_output=True, text=True)
        for shape, make in SHAPES.items():
            per_node = {}
            for n in sizes:
                path, nodes = make(folder, n)
                p = subprocess.run([args.binary, "check", "--timing", str(args.runs), str(path)],
                                   capture_output=True, text=True)
                line = p.stdout.strip()
                if p.returncode or "accepted strict" not in line or "(us: " not in line:
                    print(f"{shape} n={n}: NOT ACCEPTED: {(p.stdout + p.stderr).strip()[:300]}")
                    ok = False
                    continue
                times = [int(t) for t in line.rsplit("(us: ", 1)[1].rstrip(")").split(",")]
                med = statistics.median(times)
                per_node[n] = med * 1000 / nodes
                print(f"{shape:4} n={n:6} nodes={nodes:7} median {med / 1000:8.2f} ms "
                      f"(min {min(times) / 1000:.2f}, max {max(times) / 1000:.2f}) "
                      f"{per_node[n]:7.1f} ns/node", flush=True)
            if len(per_node) == len(sizes):
                centre = statistics.median(per_node.values())
                worst = max(abs(v / centre - 1) for v in per_node.values())
                verdict = "within" if worst <= args.tolerance else "OUTSIDE"
                ok &= worst <= args.tolerance
                print(f"{shape:4} median of medians {centre:.1f} ns/node; largest deviation "
                      f"{worst * 100:.1f} %: {verdict} ±{args.tolerance * 100:.0f} %", flush=True)
    print("growth: linear" if ok else "growth: NOT within the tolerance")
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
