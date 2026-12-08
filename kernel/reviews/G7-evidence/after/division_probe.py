import logging, os, sys
sys.path.insert(0, ".")
logging.disable(logging.WARNING)
from wrap.cli import setup_prover, execute_script
for backend in ("kernel", "fellowship"):
    p = setup_prover(backend=backend)
    try:
        execute_script(p, "lib/division.fspy", strict=False, isolate=False)
    except Exception as e:
        print(backend, "raised", type(e).__name__, str(e)[:120])
    print(backend, "logic", p.doc.logic, "minimal", p.doc.minimal, "declarations", list(p.declarations))
    p.close()
