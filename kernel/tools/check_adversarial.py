"""Check the reviewers' certificates (kernel/tests/adversarial/terms) with aida-kernel check.

Each must give its own verdict, except those listed in kernel/tests/superseded-by-decision.txt,
which must be refused with the code listed there (a decision of the author superseded the
reviewer's expectation; the certificate itself is never changed).
"""
import subprocess
import sys
from pathlib import Path

KERNEL = Path(__file__).resolve().parents[1]


def main(binary: str) -> int:
    listed = {}
    for line in (KERNEL / "tests/superseded-by-decision.txt").read_text().splitlines():
        if line.strip() and not line.startswith("#"):
            name, decision, verdict, code = line.split()[:4]
            assert verdict in ("refused", "accepted"), line
            listed[name] = (decision, f"{verdict} {code}")
    certs = sorted((KERNEL / "tests/adversarial/terms").glob("*.cert"))
    own = [str(c) for c in certs if c.name not in listed]
    failed = subprocess.run([binary, "check", *own]).returncode != 0
    for name, (decision, code) in sorted(listed.items()):
        p = subprocess.run([binary, "check", str(KERNEL / "tests/adversarial/terms" / name)],
                           capture_output=True, text=True)
        out = (p.stdout + p.stderr).strip()
        verdict, what = code.split(" ", 1)
        ok = (f"FAIL {what} (" in out) if verdict == "refused" else (f"got accepted {what}" in out or out.endswith(f": accepted {what}"))
        print(f"{name}: superseded by {decision}, {code if ok else 'NOT as listed: ' + out}")
        failed |= not ok
    print(f"{len(own)} certificate(s) with their own verdict, {len(listed)} superseded by a decision")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1]))
