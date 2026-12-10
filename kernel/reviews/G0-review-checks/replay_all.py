import os, sys, collections
from concurrent.futures import ThreadPoolExecutor
import spot  # spot.py, next to this file
d = sys.argv[1]
ids = sorted(f[:-4] for f in os.listdir(f"{spot.K}/kernel/{d}/certs"))
def one(cid):
    try: return cid, spot.check(d, cid)
    except Exception as e: return cid, ("?", 0, 0, [f"EXC {type(e).__name__}: {e}"])
bad = 0; c = collections.Counter()
with ThreadPoolExecutor(6) as pool:
    for cid, (outcome, ncmd, nrep, problems) in pool.map(one, ids):
        problems = [p for p in problems if p]
        c[(outcome, bool(problems))] += 1
        if problems:
            bad += 1
            if bad <= 25:
                print(cid, outcome); [print("   ", p[:500]) for p in problems]
print(d, len(ids), "problems:", bad, dict(c))
