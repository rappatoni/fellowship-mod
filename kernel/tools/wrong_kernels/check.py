"""Run once per case with the chosen module first on PYTHONPATH and private audit/log paths.

Arguments: fresh|delta|equal and baseline|mutant. Issue submission is always disabled.
"""
import json
import os
import sys
import time
from pathlib import Path

import aida_kernel

from core.ac import kernel_tree
from core.dc.typecheck import TypeCheckFailed, _typecheck_shadow
from wrap.audit.fellowship_leg import replay_input
from wrap.audit.kernel import submit_certificate

case, build = sys.argv[1:]
assert os.environ["ACDC_AUDIT_ISSUES"] == "off"
root = Path(os.environ["ACDC_AUDIT_DIR"])
source = Path("kernel/tests/adversarial/terms")
if case in ("fresh", "delta"):
    name = {"fresh": "variable-in-a-hypothesis", "delta": "peirce-lj"}[case]
    certificate = (source / (name + ".cert")).read_text()
    if case == "fresh":
        # The wrapper requires parentheses around a quantifier in the consequent.
        certificate = certificate.replace("-> forall z:N, P [z]", "-> (forall z:N, P [z])")
else:
    certificate = """aida-certificate 1
id equality-control
logic lk full
declare AlphaPrivate, BetaPrivate : bool.
declare witnessPrivate : (AlphaPrivate).
statement theorem conclusionPrivate : (BetaPrivate).
side proof
term-origin caller
term witnessPrivate
"""
certificate = "".join(line for line in certificate.splitlines(True) if not line.startswith("verdict "))
verdict, sites = aida_kernel.check_direct(certificate)
accepted = verdict.startswith("accepted")
print("module:", aida_kernel.__file__, "kernel:", verdict, flush=True)
assert accepted == (build == "mutant")
certificate += f"verdict {verdict}\n" + "".join(f"site {s}\n" for s in sites)
os.environ["ACDC_AUDIT"] = "off"
with replay_input(certificate) as (args, _, _):
    try:
        _typecheck_shadow(*args)
    except TypeCheckFailed as exc:
        print("Fellowship refusal:", exc)
    else:
        raise AssertionError("Fellowship accepted the invalid term")
print("shadow mismatches:", len(kernel_tree.MISMATCHES), flush=True)
assert bool(kernel_tree.MISMATCHES) == accepted
if accepted:
    os.environ["ACDC_AUDIT"] = "on"
    assert submit_certificate(certificate, "G6 mutation control")
    for _ in range(600):
        alarms = list((root / "alarms").glob("*.alarm"))
        if alarms:
            break
        time.sleep(0.5)
    assert len(alarms) == 1
    record = json.loads((root / "audit.jsonl").read_text())
    print(json.dumps(record, indent=2))
    assert record["verdict"] == "diverge"
    body = next((root / "reports").glob("*/public.md")).read_text()
    assert "Private" not in body and "term " not in body and "statement " not in body
