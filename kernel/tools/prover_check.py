"""Rocq and Vampire on kept files of a triple check, one line per check, so that two machines
can be compared by `diff` (plan item 27: Rocq and Vampire on the Mac Mini).

    prover_check.py WORK_DIR ID [ID ...] [--vampire-time S]

For each ID, in a scratch copy of WORK_DIR/ID: `rocq compile` on the exported `closed.v` as
it is and with Rocq's `ex_intro` hint (as triple_check.py tries it), and Vampire on
`closed.p` (the conjecture) and `axioms.p` (the axioms alone) where they exist.  Rocq is
reported by its exit status and its first error line, Vampire by its SZS status.
AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import argparse
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

HINT = "Arguments ex_intro _ _ & _ _."


def rocq(directory: Path, name: str) -> str:
    p = subprocess.run(["rocq", "compile", name], cwd=directory, capture_output=True, text=True, timeout=300)
    if p.returncode == 0:
        return "compiles"
    lines = (p.stdout + p.stderr).splitlines()
    i = next((k for k, ln in enumerate(lines) if ln.startswith("Error")), None)
    if i is None:
        return f"exit {p.returncode}"
    return "refused: " + " ".join(x.strip() for x in lines[i:i + 3])[:160]


def vampire(path: Path, seconds: int) -> str:
    p = subprocess.run(["vampire", "--mode", "casc", "-t", str(seconds), str(path)], capture_output=True,
                       text=True, timeout=seconds + 30)
    m = re.search(r"SZS status (\w+)", p.stdout)
    return m.group(1) if m else "no status"


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("work", type=Path)
    ap.add_argument("ids", nargs="+")
    ap.add_argument("--vampire-time", type=int, default=10)
    args = ap.parse_args(argv)
    for i in args.ids:
        with tempfile.TemporaryDirectory() as tmp:
            d = Path(tmp)
            for f in (args.work / i).iterdir():
                shutil.copy(f, d / f.name)
            if (d / "closed.v").exists():
                print(f"{i} rocq as exported: {rocq(d, 'closed.v')}")
                lines = (d / "closed.v").read_text().splitlines()
                (d / "hinted.v").write_text("\n".join(lines[:1] + [HINT] + lines[1:]) + "\n")
                print(f"{i} rocq with the hint: {rocq(d, 'hinted.v')}")
            for name in ("closed.p", "axioms.p"):
                if (d / name).exists():
                    print(f"{i} vampire {name}: {vampire(d / name, args.vampire_time)}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
