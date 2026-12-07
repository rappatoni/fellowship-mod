import json,collections,sys
rows=[json.loads(l) for l in open(sys.argv[1])]
mut=[r for r in rows if "replay" in r and r.get("kind")!="unchanged"]
base=[r for r in rows if r.get("kind")=="unchanged"]
print(len({r["script"] for r in rows}),"scripts;",len(base),"statements;",len(mut),"changed terms")
print("unchanged and accepted by both; the site comparison:",dict(collections.Counter(r.get("sites","-").split(":")[0] for r in base if r["direct"]=="accepted" and r["replay"]=="accepted")))
def cls(s):
    return "agree" if s=="agree" else "a site without a proposition" if "no proposition" in s else "a site with another proposition" if "the term has" in s and "the kernel reports" in s and " a " not in s.split("the term has")[1][:3] else "another kind or side" if "the kernel reports" in s else s[:50]
ra=[r for r in mut if r["replay"].startswith("refused") and r["direct"]=="accepted"]
print("replay refuses, kernel accepts:",len(ra),dict(collections.Counter(cls(r.get("sites","-")) for r in ra)))
aa=[r for r in mut if r["replay"]=="accepted" and r["direct"]=="accepted"]
print("accepted by both:",len(aa),dict(collections.Counter(cls(r.get("sites","-")) for r in aa)))
for r in ra:
    if r.get("sites")=="agree": print("  AGREE BUT REPLAY REFUSES:",r["kind"],r["script"],r["statement"][:50],"|",r["replay_message"][-150:])
print("notes:",[r for r in rows if "note" in r][:5])
