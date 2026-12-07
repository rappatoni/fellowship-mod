"""Five deliberately wrong checkers; for each: do the Rust tests, the reviewer's 18 certificates, my
unseen certificates and the committed corpus notice?  Run in /tmp/g2-fable on the Mac Mini."""
import pathlib, subprocess, shutil, os
root = pathlib.Path("/tmp/g2-fable")
src = root / "kernel/crates/aida-kernel/src"
orig = {f: (src / f).read_text() for f in ("check.rs", "subst.rs")}
env = dict(os.environ, PATH=os.path.expanduser("~/.cargo/bin") + ":" + os.environ["PATH"])
MUT = [
 ("lj-keeps-conclusions-in-t*e", "check.rs", "self.child(1, |c| c.dropped(|c| c.term(t, a1)))?;", "self.child(1, |c| c.term(t, a1))?;"),
 ("lam-binder-not-fresh", "check.rs", "self.annotation(*given, a1)?;\n                self.fresh(*x)?;", "self.annotation(*given, a1)?;"),
 ("leaf-up-to-bound-names", "check.rs", "Some(p) if p == a => Ok(()),", "Some(p) if p == a || alpha_eq(self.st, p, a).unwrap_or(false) => Ok(()),"),
 ("instance-in-body-as-fellowship", "subst.rs", "let target = if rest.is_empty() { body } else { st.prop(Prop::Quant(q, rest.to_vec(), s, body))? };\n    subst(st, target, n, u).map(Some)",
  "let b = subst(st, body, n, u)?;\n    if rest.is_empty() { Ok(Some(b)) } else { st.prop(Prop::Quant(q, rest.to_vec(), s, b)).map(Some) }"),
 ("first-order-binder-not-fresh", "check.rs", "fn fresh1(&self, x: Name) -> R<()> {\n        if x == self.affine {\n            return self.fail(Error::AffineFirstOrderBinder);\n        }\n        self.fresh(x)", "fn fresh1(&self, x: Name) -> R<()> {\n        if x == self.affine {\n            return self.fail(Error::AffineFirstOrderBinder);\n        }\n        Ok(())"),
 ("colam-keeps-outer-conclusions-lj", "check.rs", "self.child(1, |c| c.dropped(|c| c.with_ccl(x, a2, |c| c.ctx(body, a1))))", "self.child(1, |c| c.with_ccl(x, a2, |c| c.ctx(body, a1)))"),
 ("mutilde-term-keeps-conclusions-lj", "check.rs", "c.child(1, |c| c.dropped(|c| c.term(&cmd.term, p)))?;\n                    c.child(2, |c| c.ctx(&cmd.ctx, p))", "c.child(1, |c| c.term(&cmd.term, p))?;\n                    c.child(2, |c| c.ctx(&cmd.ctx, p))"),
 ("witness-sort-unchecked", "check.rs", "if found == s {\n            Ok(())\n        } else {\n            self.fail(Error::TypeMismatch(u, found, s))\n        }", "let _ = (found, s);\n        Ok(())"),
]
def run(cmd):
    return subprocess.run(cmd, cwd=root / "kernel", env=env, capture_output=True, text=True)
def fails(args):
    p = run(["target/release/aida-kernel", "check", *args])
    return sum(1 for l in p.stderr.splitlines() if ": FAIL " in l)
def measure():
    b = run(["cargo", "build", "--release", "-q"])
    if b.returncode: return "BUILD FAILED " + b.stderr[-300:]
    t = run(["cargo", "test", "-q"])
    failed = sum(int(l.split("; ")[1].split()[0]) for l in t.stdout.splitlines() if l.startswith("test result"))
    adv = fails(sorted(map(str, (root / "kernel/tests/adversarial/terms").glob("*.cert"))))
    unseen = fails(sorted(map(str, (root / "unseen").glob("*.cert"))))
    corpus = fails(["--recorded", *sorted(map(str, (root / "kernel/corpus/certs").glob("*.cert")))])
    return f"rust tests failed {failed}; reviewer certs failing {adv}; unseen certs failing {unseen}; corpus certs failing {corpus}"
print("baseline:", measure(), flush=True)
for name, f, old, new in MUT:
    text = orig[f]
    if text.count(old) != 1:
        print(name, ": PATTERN NOT FOUND", text.count(old), flush=True); continue
    (src / f).write_text(text.replace(old, new))
    print(name, ":", measure(), flush=True)
    (src / f).write_text(text)
print("restored:", measure(), flush=True)
