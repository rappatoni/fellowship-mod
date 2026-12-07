"""Wrong checkers made by hand for gate G3: the eight of G2 again, and eleven in the substitution,
the instance, the quantifier rules and the comparison up to bound names.  For each: do the Rust
tests (which now read the reviewer's certificates and the committed corpus), the reviewer's
certificates through the command-line tool, and 3,000 seeds of the generator notice?
Run in /tmp/g3-fable on the Mac Mini (a git archive of cc6f0cf with the Mini's pinned fsp).
AI-written (Claude Fable 5.2, the reviewing session)."""
import pathlib, subprocess, os, sys
root = pathlib.Path("/tmp/g3-fable")
src = root / "kernel/crates/aida-kernel/src"
orig = {f: (src / f).read_text() for f in ("check.rs", "subst.rs", "alpha.rs")}
env = dict(os.environ, PATH=os.path.expanduser("~/.cargo/bin") + ":" + os.environ["PATH"])
PY = os.path.expanduser("~/Work/Uni/fellowship-mod-kernel/.venv/bin/python")
FRESH1 = "fn fresh1(&self, x: Name) -> Result<(), Refusal> {\n        if x == self.affine {\n            return self.fail(Error::AffineFirstOrderBinder);\n        }\n        self.fresh(x)"
MUT = [
 # the eight of G2
 ("lj-keeps-conclusions-in-t*e", "check.rs", "self.child(1, |c| c.dropped(|c| c.term(t, a1)))?;", "self.child(1, |c| c.term(t, a1))?;"),
 ("lam-binder-not-fresh", "check.rs", "self.annotation(*given, a1)?;\n                self.fresh(*x)?;", "self.annotation(*given, a1)?;"),
 ("leaf-up-to-bound-names", "check.rs", "Some(p) if p == a => Ok(()),", "Some(p) if p == a || alpha_eq(self.st, p, a).unwrap_or(false) => Ok(()),"),
 ("instance-in-body-as-fellowship", "subst.rs", "let target = if rest.is_empty() { body } else { st.prop(Prop::Quant(q, rest.to_vec(), s, body))? };\n    subst(st, target, n, u).map(Some)",
  "let b = subst(st, body, n, u)?;\n    if rest.is_empty() { Ok(Some(b)) } else { st.prop(Prop::Quant(q, rest.to_vec(), s, b)).map(Some) }"),
 ("first-order-binder-not-fresh", "check.rs", FRESH1, FRESH1.replace("self.fresh(x)", "Ok(())")),
 ("colam-keeps-outer-conclusions-lj", "check.rs", "self.child(1, |c| c.dropped(|c| c.with_ccl(x, a2, |c| c.ctx(body, a1))))", "self.child(1, |c| c.with_ccl(x, a2, |c| c.ctx(body, a1)))"),
 ("mutilde-term-keeps-conclusions-lj", "check.rs", "c.child(1, |c| c.dropped(|c| c.term(&cmd.term, p)))?;\n                    c.child(2, |c| c.ctx(&cmd.ctx, p))", "c.child(1, |c| c.term(&cmd.term, p))?;\n                    c.child(2, |c| c.ctx(&cmd.ctx, p))"),
 ("witness-sort-unchecked", "check.rs", "if found == s {\n            Ok(())\n        } else {\n            self.fail(Error::TypeMismatch(u, found, s))\n        }", "let _ = (found, s);\n        Ok(())"),
 # substitution
 ("subst-never-renames-a-binder", "subst.rs", "if captured.contains(&m) {", "if false && captured.contains(&m) {"),
 ("subst-variant-ignores-the-body", "subst.rs", "            taken.extend_from_slice(st.free_names(body)?);\n", ""),
 ("subst-variant-ignores-the-term", "subst.rs", "            taken.extend_from_slice(&captured);\n", ""),
 ("subst-goes-under-a-binder-of-the-same-name", "subst.rs", "if names.contains(&n) || !st.free_names(body)?.contains(&n) {", "if !st.free_names(body)?.contains(&n) {"),
 ("subst-into-a-predicate-variable-does-nothing", "subst.rs", "if m == n {\n                Err(Error::PredicateVariable(n))\n            } else {\n                Ok(p)\n            }", "let _ = (m, n);\n            Ok(p)"),
 ("subst-leaves-the-argument-of-an-application", "subst.rs", "let t2 = term_subst(st, t, n, u)?;", "let t2 = if st.free_names(q)?.is_empty() { term_subst(st, t, n, u)? } else { t };"),
 ("instance-drops-the-other-names", "subst.rs", "let target = if rest.is_empty() { body } else { st.prop(Prop::Quant(q, rest.to_vec(), s, body))? };", "let target = body; let _ = (q, s, rest);"),
 # quantifier rules
 ("quantifier-kind-not-looked-at", "check.rs", "Prop::Quant(k, _, s, _) if *k == q => Ok(*s),", "Prop::Quant(_, _, s, _) => { let _ = q; Ok(*s) }"),
 ("variable-binder-sort-not-compared", "check.rs", "self.fresh1(*x)?;\n                if *s != sort {\n                    return self.fail(Error::AnnotationMismatch);\n                }\n                let var = self.st.term(FoTerm::Sym(*x));\n                let var = self.lift(var)?;\n                let b = self.instance(a, var)?;\n                let x = *x;\n                self.child(1, |c| c.with_var(x, sort, |c| c.term(body, b)))",
  "self.fresh1(*x)?;\n                let _ = s;\n                let var = self.st.term(FoTerm::Sym(*x));\n                let var = self.lift(var)?;\n                let b = self.instance(a, var)?;\n                let x = *x;\n                self.child(1, |c| c.with_var(x, sort, |c| c.term(body, b)))"),
 ("variable-stays-in-scope-after-its-binder", "check.rs", "let r = f(self);\n        self.xi.pop();\n        self.sigma.reset(mark);\n        r", "let r = f(self);\n        self.xi.pop();\n        let _ = mark;\n        r"),
 # comparison up to bound names
 ("bound-propositional-symbols-compared-by-name", "alpha.rs", "(Prop::Sym(x), Prop::Sym(y)) => match (level(&e.left, *x), level(&e.right, *y)) {\n            (Some(i), Some(j)) => i == j,\n            (None, None) => x == y,\n            _ => false,\n        },", "(Prop::Sym(x), Prop::Sym(y)) => x == y,"),
]
def run(cmd, cwd=root / "kernel"):
    return subprocess.run(cmd, cwd=cwd, env=env, capture_output=True, text=True)
def measure():
    b = run(["cargo", "build", "--release", "-q"])
    if b.returncode: return "BUILD FAILED " + b.stderr[-400:]
    t = run(["cargo", "test", "-q"])
    failed = 0
    for l in t.stdout.splitlines():
        if l.startswith("test result"):
            failed += int(l.split("; ")[1].split()[0])
    if t.returncode and not failed: failed = -1
    p = run(["target/release/aida-kernel", "check", *sorted(map(str, (root / "kernel/tests/adversarial/terms").glob("*.cert")))])
    adv = sum(1 for l in (p.stderr + p.stdout).splitlines() if ": FAIL " in l)
    if os.environ.get("G3_NO_GENERATOR"): return f"rust tests failed {failed}; reviewer certs failing {adv}"
    g = run([PY, "kernel/tools/gen_fuzz.py", "kernel/target/release/aida-kernel", "--count", "3000", "--start", "500000", "--jobs", "8", "--failures", "/tmp/g3-fable/fail-hand"], cwd=root)
    last = [l for l in g.stdout.splitlines() if "disagreement(s)" in l]
    gen = last[0] if last else "GENERATOR DID NOT FINISH " + g.stderr[-200:]
    return f"rust tests failed {failed}; reviewer certs failing {adv}; generator: {gen}"
print("baseline:", measure(), flush=True)
for name, f, old, new in MUT:
    text = orig[f]
    if text.count(old) != 1:
        print(name, ": PATTERN NOT FOUND", text.count(old), flush=True); continue
    (src / f).write_text(text.replace(old, new))
    print(name, ":", measure(), flush=True)
    (src / f).write_text(text)
print("restored:", measure(), flush=True)
