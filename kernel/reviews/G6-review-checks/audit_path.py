"""Gate G6, reviewer's check (Claude Fable 5.2): the audit through the session's own path.
A session on the kernel backend with the audit on at rate 1 proves a statement by steps and
says `qed`; nothing here calls the audit.  `wrong`: the module is built from an engine whose
`axiom x` closes any goal and a checker whose leaf comparison always succeeds, so a wrong
theorem is stored; an alarm must follow.  `right`: the released module, a right theorem, Rocq
and Vampire not on PATH: no alarm, the missing tools logged."""
import json, logging, os, sys, time
from pathlib import Path
sys.path.insert(0, str(Path.cwd()))
case = sys.argv[1]
os.environ.update(ACDC_BACKEND="kernel", ACDC_AUDIT="on", ACDC_AUDIT_RATE_KERNEL="1",
                  ACDC_AUDIT_ISSUES="off", ACDC_AUDIT_IDLE="1")
root = Path(os.environ["ACDC_AUDIT_DIR"])
logging.basicConfig(level=logging.WARNING, stream=sys.stdout)
import aida_kernel
from wrap.cli import setup_prover
print("module:", aida_kernel.__file__)
p = setup_prover()
goal = "APriv -> BPriv" if case == "wrong" else "APriv -> APriv"
for c in ["lk.", "declare APriv, BPriv : bool.", f"theorem tPriv : ({goal}).", "elim x.", "axiom x.", "qed."]:
    t = time.perf_counter()
    try:
        p.send_command(c); r = "accepted"
    except Exception as e:
        r = f"refused: {str(e)[:120]}"
    print(f"{c:36s} {r}  ({(time.perf_counter() - t) * 1000:.1f} ms)")
print("tPriv stored:", "tPriv" in p.declarations)
p.close()
for _ in range(240):
    if (root / "audit.jsonl").exists():
        break
    time.sleep(0.5)
print("audit.jsonl:", (root / "audit.jsonl").read_text()[:1500] if (root / "audit.jsonl").exists() else "NONE after 120 s")
alarms_ = sorted((root / "alarms").glob("*")) if (root / "alarms").exists() else []
print("alarm files:", len(alarms_))
for body in root.glob("reports/*/public.md"):
    text = body.read_text()
    print("--- public body:\n" + text)
    print("statement text in the public body:", any(w in text for w in ("Priv", "theorem", "->", "term ")))
    print("report directory holds:", sorted(x.name for x in body.parent.iterdir()))
from wrap.audit import alarms
print("a new session's look for alarms:", alarms.check(force=True))
