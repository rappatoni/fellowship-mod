"""Gate G4, reviewer's check (Claude Fable 5.2): does the shadow run notice a wrong kernel?

For each wrong checker (one change in kernel/crates/aida-kernel/src/check.rs of a scratch
copy), the module `aida_kernel` is built from it and used for
 (a) the whole suite with the slow tests, both switches on `shadow`
     (the implementer's evidence for M5), and
 (b) the reviewer's changed terms through both routes (route_mutants.py) on every fourth
     script.
Reported: (a) tests failing beyond the baseline's and the mismatches logged; (b) changed terms
the replay refuses and the wrong kernel accepts.

    python wrong_modules.py            # on the Mac Mini, in /tmp/g4-fable
"""
import json, os, pathlib, re, shutil, subprocess, sys

ROOT = pathlib.Path("/tmp/g4-fable")
WORK = pathlib.Path("/tmp/g4-wrong")
VENV = pathlib.Path(os.path.expanduser("~/Work/Uni/fellowship-mod-kernel/.venv"))
FSP = os.path.expanduser("~/Work/Uni/fellowship-mod-kernel/wrap/fellowship/fsp")
ENV = dict(os.environ, PATH=os.path.expanduser("~/.cargo/bin") + ":" + os.environ["PATH"], ACDC_FSP=FSP)
MUT = [
    ("unchanged", None, None),
    ("leaf-always-equal", "Some(p) if p == a => Ok(()),", "Some(_) => Ok(()),"),
    ("annotation-never-compared", "if self.lift(alpha_eq(self.st, given, expected))? {", "if self.lift(alpha_eq(self.st, given, expected))? || true {"),
    ("lam-binder-not-fresh", "self.annotation(*given, a1)?;\n                self.fresh(*x)?;", "self.annotation(*given, a1)?;"),
    ("lj-keeps-conclusions-in-t*e", "self.child(1, |c| c.dropped(|c| c.term(t, a1)))?;", "self.child(1, |c| c.term(t, a1))?;"),
]
only = sys.argv[1:]


def sh(cmd, cwd, env=ENV, timeout=3600):
    return subprocess.run(cmd, cwd=cwd, env=env, capture_output=True, text=True, timeout=timeout)


scripts = sorted(p.relative_to(ROOT).as_posix() for p in ROOT.rglob("*.fspy") if ".venv" not in p.parts and "target" not in p.parts)[::4]
for name, old, new in MUT:
    if only and name not in only:
        continue
    d = WORK / name
    shutil.rmtree(d, ignore_errors=True)
    d.mkdir(parents=True)
    sh(["sh", "-c", f"tar -cf - --exclude target kernel | tar -xf - -C {d}"], ROOT)
    f = d / "kernel/crates/aida-kernel/src/check.rs"
    text = f.read_text()
    if old is not None:
        assert text.count(old) == 1, (name, text.count(old))
        f.write_text(text.replace(old, new))
    b = sh([str(VENV / "bin/maturin"), "build", "--release", "-q", "-o", str(d / "wheel")], d / "kernel/crates/aida-kernel-py",
           env=dict(ENV, PYO3_PYTHON=str(VENV / "bin/python"), CARGO_TARGET_DIR=str(WORK / "target")))
    wheels = list((d / "wheel").glob("*.whl"))
    if not wheels:
        print(f"{name}: BUILD FAILED {b.stderr[-300:]}", flush=True)
        continue
    sh(["unzip", "-q", "-o", str(wheels[0]), "-d", str(d / "site")], d)
    env = dict(ENV, PYTHONPATH=f"{d / 'site'}:{ROOT}", ACDC_PARSER="shadow", ACDC_TYPECHECK_ROUTE="shadow",
               ACDC_SHADOW_LOG=str(d / "shadow-mismatches.jsonl"), ACDC_SHADOW_STATS=str(d / "shadow-stats.jsonl"))
    t = sh([str(VENV / "bin/pytest"), "-q", "-n", "8", "-m", "slow or not slow", "tests", "-p", "no:cacheprovider"], ROOT, env=env)
    (d / "suite.log").write_text(t.stdout[-200000:] + t.stderr[-5000:])
    failed = sorted(set(re.findall(r"^FAILED (\S+)", t.stdout, re.M)))
    (d / "failed.txt").write_text("\n".join(failed) + "\n")
    last = t.stdout.strip().splitlines()[-1] if t.stdout.strip() else "no output"
    log = d / "shadow-mismatches.jsonl"
    mism = [json.loads(l) for l in log.read_text().splitlines()] if log.exists() else []
    kinds = {}
    for m in mism:
        k = m["kind"] + (": replay " + ("accepted" if m.get("replay") == "accepted" else "refused") + ", direct " +
                         ("accepted" if m.get("direct") == "accepted" else "refused") if m["kind"] == "typecheck" else "")
        kinds[k] = kinds.get(k, 0) + 1
    print(f"{name}: suite on shadow: {last}; {len(failed)} failed; mismatches logged: {kinds or 0}", flush=True)
    env2 = dict(ENV, PYTHONPATH=f"{d / 'site'}:{ROOT}")
    m = sh([str(VENV / "bin/python"), str(ROOT / "logs/route_mutants.py"), str(d / "route-mutants.jsonl"), "--jobs", "8",
            "--statements", "12", "--mutants", "40", "--scripts", *scripts], ROOT, env=env2)
    rows = [json.loads(l) for l in (d / "route-mutants.jsonl").read_text().splitlines()]
    mut = [r for r in rows if "replay" in r and r.get("kind") != "unchanged"]
    ra = [r for r in mut if r["replay"].startswith("refused") and r["direct"] == "accepted"]
    site = [r for r in ra if r["kind"] in ("site-prop", "site-prop-none") or re.search(r"/(goal|laog|deleg|geled)/2\.$", r.get("replay_message", ""))]
    ar = [r for r in mut if r["replay"] == "accepted" and r["direct"].startswith("refused")]
    print(f"{name}: changed terms: {len(mut)}; replay refuses and the kernel accepts: {len(ra)}, of which a site's "
          f"proposition {len(site)}, others {len(ra) - len(site)}; replay accepts and the kernel refuses: {len(ar)}", flush=True)
