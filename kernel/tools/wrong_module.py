"""Build the module ``aida_kernel`` from a checker with one deliberate fault, to see whether a
comparison of the two type-check routes notices it (G4 condition 6: the wrong checker
``lj-keeps-conclusions-in-t*e`` must give a term the replay refuses and the kernel accepts).

    .venv/bin/python kernel/tools/wrong_module.py NAME OUTDIR
    PYTHONPATH=OUTDIR/site .venv/bin/python kernel/tools/route_mutants.py OUT.jsonl ...

NAME is a wrong checker of the G3 reviewer's ``kernel/reviews/G3-review-checks/hand_mutants.py``
(read as ``generator_vs_mutants.py`` reads it), or ``unchanged``.  A copy of ``kernel/`` (without
its build) is made in OUTDIR, the change applied there, the module built with maturin and
unpacked into OUTDIR/site, which is put first on PYTHONPATH to use it.  The working tree is
not touched.  AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
from generator_vs_mutants import wrong_checkers  # noqa: E402


def main(argv=None) -> int:
    args = sys.argv[1:] if argv is None else argv
    if len(args) != 2:
        print(__doc__)
        return 2
    name, out = args[0], Path(args[1]).resolve()
    shutil.rmtree(out, ignore_errors=True)
    out.mkdir(parents=True)
    shutil.copytree(ROOT / "kernel", out / "kernel", ignore=shutil.ignore_patterns("target", "target-*"))
    if name != "unchanged":
        f, old, new = wrong_checkers()[name]
        src = out / "kernel/crates/aida-kernel/src" / f
        text = src.read_text()
        if text.count(old) != 1:
            print(f"{name}: the change does not apply to {f}")
            return 1
        src.write_text(text.replace(old, new))
    python = Path(sys.executable)
    env = dict(os.environ, PATH=os.path.expanduser("~/.cargo/bin") + ":" + os.environ["PATH"],
               PYO3_PYTHON=str(python), CARGO_TARGET_DIR=str(out / "target"))
    maturin = python.parent / "maturin"
    b = subprocess.run([str(maturin), "build", "--release", "-q", "-o", str(out / "wheel")],
                       cwd=out / "kernel/crates/aida-kernel-py", env=env, capture_output=True, text=True)
    wheels = sorted((out / "wheel").glob("*.whl"))
    if b.returncode or not wheels:
        print(f"{name}: the build failed\n{b.stderr[-1500:]}")
        return 1
    subprocess.run(["unzip", "-q", "-o", str(wheels[0]), "-d", str(out / "site")], check=True)
    where = subprocess.run([str(python), "-c", "import aida_kernel; print(aida_kernel.__file__)"],
                           env=dict(os.environ, PYTHONPATH=str(out / "site")), capture_output=True, text=True)
    print(f"{name}: built; with PYTHONPATH={out / 'site'} the module is {where.stdout.strip() or where.stderr[-300:]}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
