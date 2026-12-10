"""Plan item 37, reviewer: the decided refusals of the environment at the top level, where a
refusal is a note and not an error (D-12)."""
import os, sys
from pathlib import Path
sys.path.insert(0, str(Path.cwd()))
os.environ["ACDC_BACKEND"] = "kernel"; os.environ["ACDC_AUDIT"] = "off"
from wrap.cli import setup_prover
p = setup_prover()
for c in ["lk.", "declare A, B : bool.", "declare N : type.", "declare c : N.", "declare a : (A).", "deny d : (B).",
          "declare a : (B).", "deny a : (B).", "declare d : (A).", "declare A : N.", "declare z : c.", "declare _ : bool.",
          "deny _ : (A).", "declare q : (forall p:bool, p).", "theorem a : (A)."]:
    try:
        st = p.send_command(c)
        r = {k: st.get(k) for k in ("errors", "notes", "warnings") if isinstance(st, dict) and st.get(k)}
    except Exception as e:
        r = f"raised: {str(e)[:200]}"
    print(f"  {c:40s} {r}")
print("declared:", {n: str(getattr(p.declarations[n], 'prop', None) or getattr(p.declarations[n], 'sort', '')) for n in ("a", "d", "z", "_", "q") if n in p.declarations})
p.close()
