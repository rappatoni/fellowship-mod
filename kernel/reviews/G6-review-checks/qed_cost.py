import os, sys, time, statistics
sys.path.insert(0, os.getcwd())
os.environ["ACDC_BACKEND"] = "kernel"
from wrap.cli import setup_prover
p = setup_prover()
for c in ["lk.", "declare A : bool."]: p.send_command(c)
ts = []
for i in range(300):
    for c in [f"theorem t{i} : (A -> A).", "elim x.", "axiom x."]: p.send_command(c)
    t = time.perf_counter(); p.send_command("qed."); ts.append((time.perf_counter() - t) * 1e6)
p.close()
print(os.environ.get("ACDC_AUDIT"), os.environ.get("ACDC_AUDIT_RATE_KERNEL", "default rate"), "qed median %.0f us, max %.0f us" % (statistics.median(ts), max(ts)))
