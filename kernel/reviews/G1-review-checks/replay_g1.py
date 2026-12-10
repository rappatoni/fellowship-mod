"""G1 review: independent replay of every certificate script (compile mode, my G0 spot.py)
and a cross-check of the kernel certificate (.cert) against the script (.fsp).
usage: replay_g1.py KERNEL_ROOT corpus|corpus-full [jobs]"""
import os, sys, re, collections
from concurrent.futures import ThreadPoolExecutor
root, d = sys.argv[1], sys.argv[2]
jobs = int(sys.argv[3]) if len(sys.argv) > 3 else 8
sys.path.insert(0, f"{root}/kernel/reviews/G0-review-checks")
import spot
C = f"{root}/kernel/{d}/certs"
ids = sorted(f[:-4] for f in os.listdir(C) if f.endswith(".fsp"))
SIDE = {"right": "rhs", "left": "lhs"}
def cross(cid):
    """The .cert must agree with the .fsp on outcome and sites."""
    p = []
    fsp = open(f"{C}/{cid}.fsp").read()
    try: cert = open(f"{C}/{cid}.cert").read()
    except FileNotFoundError: return ["no .cert"]
    outcome = re.search(r"^\(\* outcome: (.*?) \*\)$", fsp, re.M).group(1)
    v = re.search(r"^verdict (.*)$", cert, re.M)
    if not v: return ["no verdict line"]
    v = v.group(1)
    div = re.search(r"^divergence (.*)$", cert, re.M)
    if div and "fellowship accepted" in div.group(1):
        if outcome not in ("proved", "accepted"): p.append(f"divergence says fellowship accepted, outcome {outcome}")
    elif outcome == "proved" and v != "accepted strict": p.append(f"outcome proved but verdict {v!r}")
    elif outcome != "proved" and v == "accepted strict": p.append(f"verdict strict but outcome {outcome}")
    exp = [m.group(1).split(" ", 3) for m in re.finditer(r"^\(\* expected-site: (.*?) \*\)$", fsp, re.M)]
    for e in exp:
        if e[1] == "goal": e[1] = "obligation"
    got = []
    for m in re.finditer(r"^site (\S+) (\S+) (\S+) : hyps .*? ; ccls .*? ; vars .*? ; (.*)$", cert, re.M):
        got.append([m.group(1), m.group(2), SIDE.get(m.group(3), m.group(3)), m.group(4)])
    went_on = False
    r = re.search(r"^\(\* refused: step (\d+)", fsp, re.M)
    if sorted(exp) != sorted(got) and not (v.startswith("refused")):
        p.append(f"sites differ: fsp {len(exp)} cert {len(got)}: {[e for e in exp if e not in got][:2]} / {[g for g in got if g not in exp][:2]}")
    nref_f = len(re.findall(r"^\(\* refused: step ", fsp, re.M)); nref_c = len(re.findall(r"^refused-step ", cert, re.M))
    if nref_f != nref_c: p.append(f"refused steps: fsp {nref_f} cert {nref_c}")
    return p
def one(cid):
    try:
        outcome, ncmd, nrep, problems = spot.check(d, cid)
    except Exception as e:
        outcome, problems = "?", [f"EXC {type(e).__name__}: {e}"]
    try: problems = [x for x in problems if x] + ["CERT " + x for x in cross(cid)]
    except Exception as e: problems.append(f"CERT EXC {type(e).__name__}: {e}")
    return cid, outcome, problems
bad = 0; c = collections.Counter(); kinds = collections.Counter()
with ThreadPoolExecutor(jobs) as pool:
    for cid, outcome, problems in pool.map(one, ids):
        c[(outcome, bool(problems))] += 1
        if problems:
            bad += 1
            for x in problems: kinds[x.split(":")[0][:40]] += 1
            if bad <= 22:
                print(cid, outcome); [print("   ", x[:400]) for x in problems]
print(d, len(ids), "problems:", bad, dict(c)); print(dict(kinds))
