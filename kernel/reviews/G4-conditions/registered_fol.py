"""Does a registered debate fail in an lk document declaring a symbol whose sort takes a
function (G4 review 2.2, plan item 31 b)?  Run from a checkout's root:
    .venv/bin/python registered_fol.py
Each command's outcome is printed.  The debate is registered by a term (wrap/service.py
register_debate -> wrap/debate_session.local_spec): its declarations go to a second Fellowship
process through declaration_command.  Control: the same document with phi : termf -> form only
(no sort taking a function)."""
import sys
sys.path.insert(0, ".")
from wrap.cli import setup_prover
from wrap.service import Service

def doc(fol: bool) -> str:
    sort = "[termf -> form] -> form" if fol else "termf -> form"
    arg = "forallf phi" if fol else "forallf t0"
    extra = "declare phi : termf -> form.\n" if fol else "declare t0 : termf.\n"
    return f"""lk.
declare form, termf : type.
declare forallf : {sort}.
declare holds : form -> bool.
{extra}register debate r : holds ({arg}).
term "μx:holds ({arg}).<?1:holds ({arg})||x>".
cedat tempus.
"""

for fol in (True, False):
    p = setup_prover()
    try:
        report = Service.of(p).check(doc(fol))
        print("== sort taking a function" if fol else "== control: no sort taking a function")
        for e in report.entries:
            print(f"  {getattr(e, 'status', '?'):9s} {getattr(e, 'text', '')!s:45.45s} {str(getattr(e, 'message', ''))[:160]!r}")
        print("  registered:", "r" in p.debates)
    finally:
        p.close()
