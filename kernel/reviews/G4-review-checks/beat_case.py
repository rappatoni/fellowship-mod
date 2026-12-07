"""Gate G4, reviewer's check: the one changed term the replay refuses although the kernel's
sites agree with the term's (tests/discourse/beat_lattice.fspy, ~beat conrad conrad, refutation):
the affine binder of the last μ' renamed to alt2."""
import logging, sys, warnings
from copy import deepcopy
from pathlib import Path
sys.path.insert(0, str(Path.cwd()))
logging.disable(logging.WARNING)
from core.ac.ast import Mutilde, DI, ID
from core.ac.instructions import InstructionsGenerationVisitor
from core.comp.enrich import PropEnrichmentVisitor
from core.dc.argument import Argument
from core.dc.debate_graph import _peel_eta
from core.dc.typecheck import shape, shape_mismatch, _typecheck_direct, direct_certificate
from core.dc.unfold import unfold
from wrap.cli import execute_script, setup_prover
from pres.gen import ProofTermGenerationVisitor
sys.path.insert(0, str(Path(__file__).parent))
from route_mutants import nodes_of

prover = setup_prover()
with warnings.catch_warnings():
    warnings.simplefilter("ignore")
    execute_script(prover, "tests/discourse/beat_lattice.fspy", strict=False, stop_on_error=False, isolate=False, render_files=False, stop_marker=False)
    try:
        prover.send_command("discard theorem.")
    except Exception:
        pass
    doc = prover.graph
    st = [s for s in doc.statements() if doc.nodes[s[0]] == "~beat conrad conrad" and s[1] == "context"][0]
    term = unfold(doc, st)
    for name in ("_", "alt2", "zz_new"):
        t = deepcopy(term)
        hit = [n for n, _, _ in nodes_of(t) if isinstance(n, Mutilde) and n.di.name == "_" and isinstance(n.term, DI) and n.term.name == "alt1"
               and isinstance(n.context, ID) and n.context.name == "b1"]
        hit[0].di.name = name
        body = PropEnrichmentVisitor(axiom_props=prover.declarations).visit(deepcopy(t))
        instructions = list(InstructionsGenerationVisitor().return_instructions(body))
        check = Argument(prover, "typecheck_beat", "~beat conrad conrad", instructions, is_anti=True)
        check.steps_from_term = True
        check.execute()
        where = shape_mismatch(shape(_peel_eta(t)), shape(_peel_eta(check.body)))
        print(f"binder named {name}: replay", "agrees" if where is None else f"differs at {where[0][-6:]}: sent {where[1]}, rebuilt {where[2]}")
        if where is not None:
            print("   instructions:", instructions)
            print("   rebuilt:", ProofTermGenerationVisitor().visit(deepcopy(check.body)).pres[:900])
        try:
            _typecheck_direct(prover, t, "beat", "~beat conrad conrad", True)
            print("   direct: accepted")
        except Exception as e:
            print("   direct:", e)
prover.close()
