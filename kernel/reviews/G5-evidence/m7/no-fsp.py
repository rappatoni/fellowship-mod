"""Run the CLI scripts with a fail-on-start stand-in for the configured Fellowship."""
import json
import os
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
import tempfile
import sys
from kernel.tools.script_sweep import tracked, run
out = Path(sys.argv[1]).resolve()
with tempfile.TemporaryDirectory(dir=out) as d:
    stub = Path(d) / 'fsp'
    stub.write_text('#!/bin/sh\necho attempted >> "$G5_SPAWN_LOG"\nexit 97\n')
    stub.chmod(0o700)
    log = out / 'kernel-script-spawns.log'
    if log.exists():
        sys.exit("spawn log already exists")
    os.environ.update(ACDC_FSP=str(stub), G5_SPAWN_LOG=str(log))
    def check(script):
        result = run(script, 'kernel', 900)
        return {'script': script, 'status': result['status']}
    with ThreadPoolExecutor(6) as pool, (out/'no-fsp.jsonl').open('x') as f:
        rows = list(pool.map(check, tracked()))
        for row in rows:
            print(json.dumps(row), file=f)
    attempted = len(log.read_text().splitlines()) if log.exists() else 0
    print(f"{len(rows)} scripts; {sum(r['status']==0 for r in rows)} successful exits; {attempted} attempted Fellowship starts")
    sys.exit(bool(attempted) or any(r["status"] != 0 for r in rows))
