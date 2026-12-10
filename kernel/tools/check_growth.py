"""Verify the M3 generated chain fixtures with the pinned Fellowship and time the Rust checker."""

import argparse
import os
from pathlib import Path
import statistics
import subprocess
import tempfile

import reference


def main(binary):
    fsp, digest, pinned = reference.resolve()
    print(reference.describe(fsp, digest, pinned), flush=True)
    print(f"benchmark {binary} SHA-256 {reference.sha256(binary)}", flush=True)
    # Stream machine output. The reference prints the whole current term at each step.
    for k in range(4, 10):
        script = subprocess.check_output([binary, "--script", str(k)])
        with tempfile.TemporaryDirectory() as work:
            path = Path(work) / "chain.fsp"
            path.write_bytes(script)
            done = False
            with subprocess.Popen(
                [fsp, "-ascii", "-c", path],
                stdout=subprocess.PIPE,
                stderr=subprocess.STDOUT,
                env={**os.environ, "FSP_MACHINE": "1"},
            ) as p:
                for line in p.stdout:
                    if b";;BEGIN_ML_DATA;;" in line:
                        if b"(errors)" not in line:
                            raise RuntimeError(f"k={k}: Fellowship reported an error")
                        done = (
                            b'(notes "chain defined.")' in line and b"(goals )" in line
                        )
                if p.wait() or not done:
                    raise RuntimeError(
                        f"k={k}: Fellowship did not register the closed proof"
                    )
        print(f"k={k}: Fellowship accepted strict", flush=True)
    rows = subprocess.check_output([binary], text=True)
    print(rows, end="")
    samples = {}
    for line in rows.splitlines()[1:]:
        k, _, _, _, value = line.split()
        samples.setdefault(int(k), []).append(float(value))
    medians = []
    for k, values in sorted(samples.items()):
        median = statistics.median(values)
        medians.append(median)
        print(
            f"k={k}: ns/node median {median:.3f}, min {min(values):.3f}, max {max(values):.3f}"
        )
    baseline = statistics.median(medians)
    if any(abs(value / baseline - 1) > 0.25 for value in medians):
        raise SystemExit("time per node outside ±25% of the median across sizes")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("binary", type=Path)
    main(parser.parse_args().binary.resolve())
