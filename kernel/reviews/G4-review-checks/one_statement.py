"""Gate G4, reviewer's check: both routes on the statements of one script, unchanged, with the
certificate the direct route writes for those on which the routes differ."""
import json, logging, sys, warnings
from pathlib import Path
sys.path.insert(0, str(Path.cwd()))
logging.disable(logging.WARNING)
from core.dc.typecheck import TypeCheckFailed, _reason, _typecheck_direct, _typecheck_replay, direct_certificate
from core.dc.unfold import unfold
from core.dc.debate_graph import referent_scope
from core.ac import referents as referents_mod
from wrap.cli import execute_script, setup_prover

script, show = sys.argv[1], sys.argv[2:] 
prover = setup_prover()
with warnings.catch_warnings():
    warnings.simplefilter("ignore")
    execute_script(prover, script, strict=False, stop_on_error=False, isolate=False, render_files=False, stop_marker=False)
try:
    prover.send_command("discard theorem.")
except Exception:
    pass
doc = prover.graph
print("logic", prover.doc.logic, "minimal" if prover.doc.minimal else "full")
for statement in doc.statements():
    prop, anti = doc.nodes[statement[0]], statement[1] == "context"
    term = unfold(doc, statement)
    scope = dict(referent_scope(term))
    for n, srt in doc.contexts.get(statement[0]) or ():
        if referents_mod.is_referent(n) and srt:
            scope.setdefault(n, srt)
    env = ", ".join(f"{n}:{srt}" for n, srt in sorted(scope.items())) or None
    out = []
    for check in (_typecheck_replay, _typecheck_direct):
        try:
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                check(prover, term, "one", prop, anti, referents=env)
            out.append("accepted")
        except TypeCheckFailed as e:
            out.append(f"refused {_reason(e)}: {str(e)[:160]}")
    differ = out[0].split()[0] != out[1].split()[0]
    print(("DIFFER " if differ else "same   ") + f"{prop} [{statement[1]}] refs={env}\n     replay: {out[0]}\n     direct: {out[1]}")
    if differ or prop in show:
        print(direct_certificate(prover, term, "one", prop, anti, env))
prover.close()
