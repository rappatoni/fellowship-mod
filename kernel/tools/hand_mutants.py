"""Hand-made wrong checkers against the kernel's Rust tests (plan item 32 (a, c), brought up to
date at plan item 37: kernel/reviews/P37-conditions.md, condition 6).

cargo-mutants does not mutate inside a matches! pattern or remove a statement, so these few are
written by hand.  Each is applied to the sources, the whole workspace's tests run, and the
sources restored.  Run from kernel/: python3 tools/hand_mutants.py

The records of plan item 32 (kernel/reviews/G4-conditions/hand32.py, G5-evidence/m7/hand32.py)
stay as they were: their lines no longer exist since the one test first_order_quantifier.
AI-written (Claude Opus 5.5).
"""
import pathlib
import subprocess
import sys

INFER, CHECK, STATE, SUBST = (f"crates/{c}" for c in (
    "aida-kernel/src/infer.rs", "aida-kernel/src/check.rs", "aida-proofstate/src/state.rs",
    "aida-kernel/src/subst.rs"))

#: The rule's and the engine's own refusal of a quantifier that is not first-order: kept as a
#: second line of defence, but no test reaches it, since every proposition the checker or the
#: engine takes has passed prop_sort, which refuses the quantifier first (the environment's test).
UNREACHABLE = "unreachable: every proposition has passed prop_sort, which refuses first"

#: (name, file, old, new, expected): expected is "pass", "caught" or why it cannot be caught.
MUTANTS = [
    ("unchanged", None, None, None, "pass"),
    ("no-type", INFER, "Sort::Prop | Sort::Set))", "Sort::Prop))", "caught"),
    ("no-bool", INFER, "Sort::Prop | Sort::Set))", "Sort::Set))", "caught"),
    ("environment-refusal-off", INFER, "    if !first_order_quantifier(st, s)? {",
     "    if false && !first_order_quantifier(st, s)? {", "caught"),
    ("rule-refusal-off", CHECK, "if !self.lift(first_order_quantifier(self.st, s))? {",
     "if false && !self.lift(first_order_quantifier(self.st, s))? {", UNREACHABLE),
    ("engine-refusal-off", STATE, "if !first_order_quantifier(self.st, s)? {",
     "if false && !first_order_quantifier(self.st, s)? {", UNREACHABLE),
    ("own-names-not-avoided", SUBST, "            taken.extend_from_slice(&names);\n", "", "caught"),
]


def main() -> int:
    wrong = False
    for name, f, old, new, expected in MUTANTS:
        saved = None
        if f:
            p = pathlib.Path(f)
            text = p.read_text()
            assert text.count(old) == 1, name
            saved = (p, text)
            p.write_text(text.replace(old, new))
        try:
            t = subprocess.run(["cargo", "test", "-q", "--release", "--workspace", "--no-fail-fast"],
                               capture_output=True, text=True)
            failed = sorted({ln.split()[1] for ln in t.stdout.splitlines()
                             if ln.startswith("---- ") and ln.rstrip().endswith(" stdout ----")})
            got = "pass" if t.returncode == 0 else "caught"
            ok = got == expected or (got == "pass" and expected == UNREACHABLE)
            wrong |= not ok
            print(f"{name}: {'tests pass' if got == 'pass' else 'caught by ' + ', '.join(failed)}"
                  f"{'' if ok else '   NOT AS EXPECTED: ' + expected}", flush=True)
        finally:
            if saved:
                saved[0].write_text(saved[1])
    return 1 if wrong else 0


if __name__ == "__main__":
    sys.exit(main())
