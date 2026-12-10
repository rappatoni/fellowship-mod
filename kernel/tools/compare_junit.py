#!/usr/bin/env python3
"""Compare the per-test outcomes of two pytest JUnit XML reports.

    kernel/tools/compare_junit.py A.xml B.xml

Prints the counts per outcome of each and every test whose outcome
differs; exits 1 if any does.  Used to show that a change is
behaviour-preserving (kernel/PLAN.md, gate G0)."""
import sys
import xml.etree.ElementTree as ET
from collections import Counter


def outcomes(path):
    out = {}
    for case in ET.parse(path).getroot().iter("testcase"):
        name = f"{case.get('classname')}::{case.get('name')}"
        kinds = {child.tag for child in case}
        if "failure" in kinds or "error" in kinds:
            outcome = "failed" if "failure" in kinds else "error"
        elif "skipped" in kinds:
            message = next((c.get("type", "") + c.get("message", "") for c in case if c.tag == "skipped"), "")
            outcome = "xfailed" if "xfail" in message.lower() else "skipped"
        else:
            outcome = "passed"
        out[name] = outcome
    return out


def main():
    a, b = outcomes(sys.argv[1]), outcomes(sys.argv[2])
    for label, o in (("A", a), ("B", b)):
        print(label, dict(sorted(Counter(o.values()).items())), len(o), "tests")
    differ = sorted(n for n in set(a) | set(b) if a.get(n) != b.get(n))
    for n in differ:
        print(f"  {a.get(n, 'absent'):>8} -> {b.get(n, 'absent'):<8} {n}")
    print(f"{len(differ)} test(s) differ")
    return 1 if differ else 0


if __name__ == "__main__":
    sys.exit(main())
