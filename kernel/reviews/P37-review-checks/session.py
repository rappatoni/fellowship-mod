"""Plan item 37, reviewer: the decided rules through a session on the kernel backend."""
import os, sys
from pathlib import Path
sys.path.insert(0, str(Path.cwd()))
os.environ["ACDC_BACKEND"] = "kernel"; os.environ["ACDC_AUDIT"] = "off"
from wrap.cli import setup_prover
p = setup_prover()
def send(c):
    try:
        st = p.send_command(c)
        w = (st.get("warnings") if isinstance(st, dict) else None) or []
        return "accepted" + (f"  WARNING: {w}" if w else "")
    except Exception as e:
        return f"refused: {str(e)[:230]}"
def run(title, cmds):
    print("==", title)
    for c in cmds:
        print(f"  {c:52s} {send(c)}")
    send("discard theorem.")
run("set-up", ["lk.", "declare A, B : bool.", "declare N : type.", "declare P : N -> bool.", "declare R : N -> N -> bool.",
               "declare ax : (forall x:N, P [x]).", "declare a : (A).", "deny d : (B)."])
run("D-11 moxia at a proof goal, axiom at a refutation goal", ["theorem t1 : (A -> A).", "elim x.", "moxia x.", "moxia.", "axiom x.", "qed."])
run("D-11 refutation", ["antitheorem r1 : (A - A).", "elim k.", "axiom k.", "axiom.", "moxia k.", "qed."])
run("D-11 without a name: a theorem; a denial", ["theorem t2 : (A).", "axiom.", "qed.", "antitheorem r2 : (B).", "moxia.", "qed."])
run("D-11 axiom with a denial's name, moxia with a theorem's", ["antitheorem r3 : (B).", "axiom d.", "moxia a.", "moxia d.", "qed."])
run("D-01 at a step", ["theorem t3 : (forall y:N, P [y]).", "axiom ax.", "qed."])
run("D-01 at a step, wrong", ["theorem t4 : (forall y:N, forall z:N, R [y] [z]).", "axiom ax."])
run("D-08 a taken name at qed, at declare, at deny", ["theorem a : (A).", "axiom.", "qed.", "declare a : (B).", "deny a : (B).", "declare d : (A).", "declare A : N."])
run("D-04 a hypothesis takes a theorem's name", ["theorem t5 : (A -> A).", "elim a.", "axiom a.", "qed."])
run("D-17 a variable takes a theorem's name", ["theorem t6 : (forall z:N, A).", "elim a.", "axiom a.", "qed."])
run("D-02 elim on several names", ["theorem t7 : (forall x,y:N, R [x] [y] -> R [x] [y]).", "elim u.", "elim v.", "elim h.", "axiom h.", "qed."])
run("D-05, D-06, D-20 at declare", ["declare c : N.", "declare z : c.", "declare _ : bool.", "deny _ : (A).", "declare q : (forall p:bool, p)."])
print("declared:", sorted(n for n in p.declarations if n in ("t1","r1","t2","r2","r3","t3","t4","a","t5","t6","t7","z","_","q")))
p.close()
