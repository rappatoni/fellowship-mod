"""Old and new aida-kernel on every certificate of a corpus: the certificates whose report changes."""
import subprocess, sys, pathlib, concurrent.futures, json
old, new, root, out = sys.argv[1:5]
certs = sorted(pathlib.Path(root).rglob("*.cert"))
def run(b, c):
    p = subprocess.run([b, "check", str(c)], capture_output=True, text=True)
    return (p.stdout + p.stderr).strip().replace(str(c) + ": ", "")
def one(c):
    return str(c), run(old, c), run(new, c)
changed = []
with concurrent.futures.ThreadPoolExecutor(8) as pool:
    for c, a, b in pool.map(one, certs):
        if a != b:
            changed.append({"cert": c, "old": a[:600], "new": b[:600]})
pathlib.Path(out).write_text("".join(json.dumps(r) + "\n" for r in changed))
print(f"{len(certs)} certificates; {len(changed)} with another report")
for r in changed:
    print(r["cert"]); print("   old:", r["old"][:300]); print("   new:", r["new"][:300])
