"""Run each tracked CLI script under shadow and check its actual status and mismatch log."""
import concurrent.futures
import json
import os
from pathlib import Path
import subprocess
import sys
from kernel.tools.script_sweep import tracked, run
out = Path(sys.argv[1]).resolve()
os.environ.update(ACDC_SHADOW_LOG=str(out / "scripts-shadow-mismatch.jsonl"))
if Path(os.environ["ACDC_SHADOW_LOG"]).exists():
    sys.exit("evidence directory already has a mismatch log")
def check(script):
    result = run(script, "shadow", 900)
    return {"script": script, "status": result["status"]}
with concurrent.futures.ThreadPoolExecutor(6) as pool, (out / "scripts-shadow.jsonl").open("x") as f:
    rows = list(pool.map(check, tracked()))
    for row in rows:
        print(json.dumps(row), file=f)
print(f"{len(rows)} scripts; {sum(r['status'] == 0 for r in rows)} successful exits")
sys.exit(any(r["status"] != 0 for r in rows) or Path(os.environ["ACDC_SHADOW_LOG"]).exists())
