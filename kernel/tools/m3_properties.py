"""Reference-free end-to-end checks for the kernel, using the wrapper's duality fixtures."""

import argparse
from pathlib import Path
import runpy
import subprocess
import tempfile

from kernel_syntax import kernel_text
from core.ac.derived import elaborate
from core.ac.duality import dual_term, dual_prop
from core.ac.prop import Prop
from core.ac.syntax import parse_proof_term

ROOT = Path(__file__).resolve().parents[2]


def main(binary):
    proofs = runpy.run_path(str(ROOT / "tests/test_duality.py"))["PROOFS"]
    with tempfile.TemporaryDirectory() as work:
        paths = []
        for i, (p, t) in enumerate(proofs):
            prop = Prop.parse(p)
            parsed = parse_proof_term(t, category="term")
            for side, formula, body in [
                ("proof", prop, parsed),
                ("refutation", dual_prop(prop), dual_term(parsed)),
            ]:
                # Raw bodies have no synthetic wrapper. The reader must infer each command's formula.
                term = kernel_text(body)
                statement = "theorem" if side == "proof" else "antitheorem"
                path = Path(work) / f"{side}-{i}.cert"
                path.write_text(
                    f"aida-certificate 1\nid {i}\nlogic lk full\ndeclare A,B,C,P,Q : bool.\n"
                    f"statement {statement} t : ({elaborate(formula).to_command()}).\nside {side}\nterm {term}\nverdict accepted strict\n"
                )
                paths.append(path)
        subprocess.run([binary, "check", *paths], check=True)
    print(
        f"{len(proofs)} proofs and their independently constructed dual refutations accepted strict"
    )


if __name__ == "__main__":
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("binary", type=Path)
    main(ap.parse_args().binary.resolve())
