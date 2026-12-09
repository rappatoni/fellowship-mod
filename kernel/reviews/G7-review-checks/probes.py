"""Gate G7, reviewer's probes (Claude Fable 5.2).  No switch is set: the defaults decide.
  defaults   what a session is by default, and that nothing of the Fellowship route is loaded
  recording  (module with the wrong engine of G5) a recording of a wrong proof, at `dixi`
  redeclare  a name of a recording's statement is declared again before `dixi`"""
import os, subprocess, sys
from pathlib import Path
sys.path.insert(0, os.getcwd())
which = sys.argv[1]
for v in ("ACDC_BACKEND", "ACDC_PARSER", "ACDC_TYPECHECK_ROUTE", "ACDC_FSP", "FSP_PATH"):
    os.environ.pop(v, None)
os.environ["ACDC_AUDIT"] = "off"
import aida_kernel
from wrap.cli import setup_prover
from wrap.interpreter import Interpreter
print("module:", aida_kernel.__file__)
p = setup_prover()
it = Interpreter(p)
def run(text):
    try:
        for o in it.run(text):
            print(f"{text[:44]:44s} {o.status}: {(getattr(o, 'message', '') or '')[:150]}")
    except Exception as e:
        print(f"{text[:44]:44s} raised {type(e).__name__}: {str(e)[:150]}")
if which == "defaults":
    print("backend", p.backend_mode, "parser", p.parser_route, "typecheck", p.typecheck_route, type(p.backend).__name__)
    out = list(it.run(Path("tests/debates.fspy").read_text()))
    print("tests/debates.fspy:", len(out), "commands, statuses", sorted({o.status for o in out}))
    print("loaded:", {m: (m in sys.modules) for m in ("lark", "pexpect", "wrap.backends.fellowship")})
    kids = subprocess.run(["pgrep", "-P", str(os.getpid())], capture_output=True, text=True).stdout.split()
    print("child processes of this session:", len(kids))
elif which == "recording":
    for text in ["declare A, B : bool.", "argument a : (A -> B).", "elim x.", "axiom x.", "dixi."]:
        run(text)
    print("a among the arguments:", "a" in p.arguments, "; among the declarations:", "a" in p.declarations)
elif which == "redeclare":
    for text in ["declare N : type.", "declare A : bool.", "argument a : (A -> A).", "elim x.", "axiom x."]:
        run(text)
    try:
        p.send_top_level("declare A : N -> bool.")
        print("declare A : N -> bool. (while recording): accepted")
    except Exception as e:
        print("declare A : N -> bool. (while recording): refused:", str(e)[:150])
    run("dixi.")
    print("a among the arguments:", "a" in p.arguments, "; among the declarations:", "a" in p.declarations)
p.close()
