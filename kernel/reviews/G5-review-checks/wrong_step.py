"""Gate G5, reviewer's check (Claude Fable 5.2): with an engine whose `axiom x` closes a goal
whatever x proves, does `qed` store the theorem?  Run under ACDC_BACKEND=kernel with the
module built from the patched engine (g5.sh)."""
import os, sys
from pathlib import Path
sys.path.insert(0, str(Path.cwd()))
os.environ["ACDC_BACKEND"] = "kernel"
from wrap.cli import setup_prover
p = setup_prover()
def send(c):
    try:
        p.send_command(c)
        return "accepted"
    except Exception as e:
        return f"refused: {type(e).__name__}: {str(e)[:160]}"
for c in ["lk.", "declare A, B : bool.", "theorem t : (A -> B).", "elim x.", "axiom x.", "qed."]:
    print(f"{c:28s} {send(c)}")
print("t among the declarations:", "t" in p.declarations)
print(f"{'discard theorem.':28s} {send('discard theorem.')}")
for c in ["antitheorem r : (A - B).", "elim k.", "moxia k.", "qed."]:
    print(f"{c:28s} {send(c)}")
print("r among the declarations:", "r" in p.declarations)
p.close()
