"""Summary of route_mutants.py's rows: per kind of change, how the two routes answered."""
import collections, json, sys
rows = [json.loads(l) for l in open(sys.argv[1])]
notes = [r for r in rows if "note" in r]
base = [r for r in rows if r.get("kind") == "unchanged"]
mut = [r for r in rows if "replay" in r and r.get("kind") != "unchanged"]
def cls(r):
    a, b = r["replay"].split()[0], r["direct"].split()[0]
    return f"{a} / {b}"
print(f"{len({r['script'] for r in rows})} scripts; {len(base)} statements unfolded; "
      f"{sum(r['replay']=='accepted'==r['direct'] for r in base)} accepted by both unchanged; {len(mut)} changed terms")
print("unchanged:", dict(collections.Counter((r['replay'], r['direct']) for r in base if not r['replay']=='accepted'==r['direct'])))
print("logics of the changed terms:", dict(collections.Counter(r["logic"] for r in mut)))
table = collections.defaultdict(collections.Counter)
for r in mut:
    table[r["kind"]][cls(r)] += 1
cols = sorted({c for t in table.values() for c in t})
print("| kind | " + " | ".join(cols) + " |")
for k in sorted(table):
    print(f"| {k} | " + " | ".join(str(table[k][c]) for c in cols) + " |")
tot = collections.Counter(cls(r) for r in mut)
print("total:", dict(tot))
dis = [r for r in mut if r["replay"].split()[0] != r["direct"].split()[0]]
print("\ndisagreements by (kind, replay, direct):")
for k, v in sorted(collections.Counter((r["kind"], r["replay"], r["direct"]) for r in dis).items(), key=lambda x: -x[1]):
    print(f"  {v:6d}  {k}")
both = collections.Counter((r["replay"], r["direct"]) for r in mut if r["replay"].startswith("refused") and r["direct"].startswith("refused"))
print("\nboth refuse, by the two reasons:")
for k, v in sorted(both.items(), key=lambda x: -x[1])[:40]:
    print(f"  {v:6d}  {k}")
print("\nnotes:", len(notes), [n["script"] + ": " + n["note"][:80] for n in notes][:12])
print("could not be built:", collections.Counter(r["kind"] for r in rows if "built" in r))
