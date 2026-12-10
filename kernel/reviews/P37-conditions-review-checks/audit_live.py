"""Plan item 37, reviewer: the audit through a session's own path (kernel backend, audit on at
rate 1, private directory) for theorems the kernel accepts by the author's decisions.
`renamed`: the leaf's proposition is the goal's up to a bound name (D-01).
`nested`: nothing but literal identity is used, but an axiom written with nested quantifiers is
instantiated with a variable named as the inner one (the certificate prints it merged, D-02)."""
import json, logging, os, sys, time
from pathlib import Path
sys.path.insert(0, str(Path.cwd()))
case = sys.argv[1]
os.environ.update(ACDC_BACKEND="kernel", ACDC_AUDIT="on", ACDC_AUDIT_RATE_KERNEL="1", ACDC_AUDIT_ISSUES="off", ACDC_AUDIT_IDLE="1")
root = Path(os.environ["ACDC_AUDIT_DIR"])
from wrap.cli import setup_prover
p = setup_prover()
pre = ["lk.", "declare NPriv : type.", "declare PPriv : NPriv -> bool.", "declare RPriv : NPriv -> NPriv -> bool."]
cases = {
 "renamed": ["declare axPriv : (forall x:NPriv, PPriv [x]).", "theorem tPriv : (forall y:NPriv, PPriv [y]).", "axiom axPriv.", "qed."],
 "nested": ["declare axPriv : (forall a:NPriv, forall x:NPriv, RPriv [a] [x]).", "theorem tPriv : (forall x:NPriv, forall x2:NPriv, RPriv [x] [x2]).",
            "elim x.", "cut (forall a:NPriv, forall x:NPriv, RPriv [a] [x]) k.", "axiom axPriv.", "elim [x].", "moxia k.", "qed."],
 "conj": ["declare APriv : bool.", "declare axPriv : ((forall x:NPriv, PPriv [x]) /\\ APriv).", "theorem tPriv : ((forall y:NPriv, PPriv [y]) /\\ APriv).", "axiom axPriv.", "qed."],
 "plain": ["declare axPriv : (forall x:NPriv, PPriv [x]).", "theorem tPriv : (forall x:NPriv, PPriv [x]).", "axiom axPriv.", "qed."],
}
for c in pre + cases[case]:
    try:
        p.send_command(c); r = "accepted"
    except Exception as e:
        r = f"refused: {str(e)[:160]}"
    print(f"{c:86s} {r}")
print("tPriv stored:", "tPriv" in p.declarations)
p.close()
for _ in range(360):
    if (root / "audit.jsonl").exists():
        break
    time.sleep(0.5)
time.sleep(2)
if (root / "audit.jsonl").exists():
    for l in (root / "audit.jsonl").read_text().splitlines():
        d = json.loads(l); print("audit:", d.get("verdict"), "|", str(d.get("summary"))[:300], "|", (d.get("details") or {}).get("parts"))
else:
    print("audit.jsonl: NONE after 180 s")
print("alarm files:", len(list((root / "alarms").glob("*"))) if (root / "alarms").exists() else 0)
for cert in root.glob("reports/*/certificate.cert"):
    print("--- the certificate in the report:\n" + cert.read_text())
from wrap.audit import alarms
print("a new session's look for alarms:", alarms.check(force=True))
