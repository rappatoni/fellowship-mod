import sys, collections, xml.etree.ElementTree as ET
def load(p):
    out = {}
    for tc in ET.parse(p).getroot().iter("testcase"):
        k = tc.get("classname", "") + "::" + tc.get("name", "")
        st = "passed"
        for ch in tc:
            if ch.tag in ("failure", "error"): st = "failed"
            elif ch.tag == "skipped": st = "xfailed" if ch.get("type") == "pytest.xfail" else "skipped"
        out[k] = st
    return out
a, b = load(sys.argv[1]), load(sys.argv[2])
print("A", collections.Counter(a.values())); print("B", collections.Counter(b.values()))
diff = [(k, a.get(k, "absent"), b.get(k, "absent")) for k in sorted(set(a) | set(b)) if a.get(k) != b.get(k)]
print("differ:", len(diff))
for d in diff[:40]: print("  ", d)
print("failed in A:"); [print("  ", k) for k, v in sorted(a.items()) if v == "failed"]
