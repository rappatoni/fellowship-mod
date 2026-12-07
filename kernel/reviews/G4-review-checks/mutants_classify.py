"""Classifies the disagreements of route_mutants.py's rows."""
import collections, json, re, sys
rows = [json.loads(l) for f in sys.argv[1:] for l in open(f)]
mut = [r for r in rows if "replay" in r and r.get("kind") != "unchanged"]
ra = [r for r in mut if r["replay"].startswith("refused") and r["direct"] == "accepted"]
site = [r for r in ra if re.search(r"/(goal|laog|deleg|geled)/2\.$", r.get("replay_message", ""))]
print("replay refuses, kernel accepts:", len(ra), "; the replay's reasons:", dict(collections.Counter(r["replay"] for r in ra)),
      "; the shapes first differ at a site's proposition:", len(site))
other = [r for r in ra if r not in site]
print("  others:", len(other), dict(collections.Counter((r["kind"], re.sub(r".*/(\w+/\d+)\.$", r"\1", r.get("replay_message", "")[-40:])) for r in other)))
for r in other[:6]:
    print("   ", r["kind"], r["script"], "|", r["statement"][:60], "|", r["replay_message"][-200:])
    for ln in r.get("certificate", "").splitlines():
        if ln.startswith("term "):
            print("      ", ln[:500])
ar = [r for r in mut if r["replay"] == "accepted" and r["direct"].startswith("refused")]
print("replay accepts, kernel refuses:", len(ar), dict(collections.Counter((r["kind"], r["direct"]) for r in ar)))
print("  of these at the root:", sum("at root" in r.get("direct_message", "") for r in ar))
err = [r for r in mut if "error" in r["replay"] or "error" in r["direct"]]
print("errors:", dict(collections.Counter((r["replay"], r["direct"]) for r in err)))
print("by logic:", dict(collections.Counter((r["logic"], r["replay"].split()[0], r["direct"].split()[0]) for r in mut)))
both = [r for r in mut if r["replay"].startswith("refused") and r["direct"].startswith("refused")]
shape = sum(r["replay"] == "refused shape" for r in both)
unknown = sum(r["replay"] == "refused Unknown" for r in both)
same = sum(r["replay"] == r["direct"] for r in both)
print(f"both refuse: {len(both)}; the replay for the shape {shape}; Fellowship's message without a code {unknown}; "
      f"the same code {same}; different codes {len(both) - shape - unknown - same}")
