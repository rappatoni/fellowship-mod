"""Plan item 32 (a, c): four hand-made wrong checkers against the kernel's Rust tests (the new
conditions are inside a matches! pattern and a statement, which cargo-mutants does not mutate).
Run from a fresh copy's kernel/ folder."""
import pathlib, subprocess
MUT = [
    ("unchanged", None, None, None),
    ("no-type", "crates/aida-kernel/src/check.rs", "Sort::Prop | Sort::Set)", "Sort::Prop)"),
    ("no-bool", "crates/aida-kernel/src/check.rs", "Sort::Prop | Sort::Set)", "Sort::Set)"),
    ("no-refusal", "crates/aida-kernel/src/check.rs",
     "if matches!(self.lift(self.st.sort_node(result))?, Sort::Prop | Sort::Set) {",
     "if false && matches!(self.lift(self.st.sort_node(result))?, Sort::Prop | Sort::Set) {"),
    ("own-names-not-avoided", "crates/aida-kernel/src/subst.rs", "            taken.extend_from_slice(&names);\n", ""),
]
for name, f, old, new in MUT:
    saved = None
    if f:
        p = pathlib.Path(f); text = p.read_text(); assert text.count(old) == 1, name
        saved = (p, text); p.write_text(text.replace(old, new))
    try:
        t = subprocess.run(["cargo", "test", "-q", "--release", "-p", "aida-elab", "--test", "kernel_rules",
                            "--test", "checker", "--no-fail-fast"], capture_output=True, text=True)
        failed = sorted({l.split()[0] for l in t.stdout.splitlines() if l.rstrip().endswith("FAILED")})
        verdict = "tests pass" if t.returncode == 0 else "caught by " + ", ".join(failed)
        print(f"{name}: {verdict}", flush=True)
    finally:
        if saved:
            saved[0].write_text(saved[1])
