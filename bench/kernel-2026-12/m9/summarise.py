"""The final benchmarks as Org tables: median (minimum–maximum) of the five runs."""
import collections, json, statistics, sys
from pathlib import Path
d = Path(sys.argv[1])
def rows(name):
    p = d / name
    return [json.loads(l) for l in p.open()] if p.exists() else []
def fmt(xs, nd=3):
    return f"{statistics.median(xs):.{nd}f} ({min(xs):.{nd}f}–{max(xs):.{nd}f})"
m5 = rows("m5.jsonl")
print("* type check against term size (s)")
print("| k | nodes | replay (Fellowship) | direct (kernel) | direct: certificate | direct: kernel call |")
print("|---+-------+---------------------+-----------------+---------------------+---------------------|")
by = collections.defaultdict(list)
for r in m5:
    if r["measure"] == "typecheck":
        by[(r["k"], r["route"])].append(r)
for k in sorted({k for k, _ in by}):
    rp, dr = by[(k, "replay")], by[(k, "direct")]
    nodes = {r["nodes"] for r in rp + dr}
    print(f"| {k} | {'/'.join(map(str, sorted(nodes)))} | {fmt([r['total_s'] for r in rp])} | {fmt([r['total_s'] for r in dr])} | "
          f"{fmt([r['certificate_s'] for r in dr])} | {fmt([r['kernel_s'] for r in dr], 4)} |  verdicts {sorted({r.get('verdict') for r in dr})} sites {sorted({r.get('sites') for r in dr})}")
dc = [r for r in m5 if r["measure"] == "doubled-chain"]
de = [r for r in m5 if r["measure"] == "declarations"]
print(f"doubled-chain k9: binding {fmt([r['binding_s'] for r in dc],4)} s, cli {fmt([r['cli_s'] for r in dc],4)} s, reports {sorted({r['report'] for r in dc})}")
print(f"3,200 declarations, one direct check: {fmt([r['kernel_s'] for r in de],4)} s {sorted({r['verdict'] for r in de})}")
m6 = rows("m6.jsonl")
print("\n* 3,200 declarations (s)")
g = collections.defaultdict(list)
for r in m6:
    g[r.get("backend") or r["measure"]].append(r)
for key, rs in g.items():
    print(f"| {key} | {fmt([r['seconds'] for r in rs])} | mismatches {sorted({r.get('mismatches') for r in rs})} views {sorted({r.get('view_hash') for r in rs})}")
m7 = rows("m7-steps.jsonl")
print("\n* one live step (µs, middle tenth)")
g = collections.defaultdict(list)
for r in m7:
    g[r["k"]].append(r)
for k, rs in sorted(g.items()):
    print(f"| {k} | {rs[0]['steps']} | {rs[0]['open_sites']} | {fmt([r['middle_us'] for r in rs], 2)} | same_term {all(r['same_term'] for r in rs)}")
tr = rows("tree.jsonl")
print("\n* tree vs printed (s)")
g = collections.defaultdict(list)
for r in tr:
    g[(r["k"], r["mode"])].append(r)
for k in sorted({k for k, _ in g}):
    print(f"| {k} | {g[(k,'tree')][0]['arguments']} | {fmt([r['seconds'] for r in g[(k,'tree')]])} | {fmt([r['seconds'] for r in g[(k,'printed')]])} | hashes {len({r['terms_sha256'] for r in g[(k,'tree')] + g[(k,'printed')]})}")
st = rows("suite-times.jsonl")
print("\n* default test selection (s)")
g = collections.defaultdict(list)
for r in st:
    g[r["target"]].append(r)
for t, rs in g.items():
    print(f"| {t} | {fmt([r['seconds'] for r in rs], 1)} | exits {sorted({r['exit'] for r in rs})} | {sorted({r['last'][:60] for r in rs})}")
