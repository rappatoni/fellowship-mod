import json, os, sys
sys.path.insert(0, ".")
import aida_kernel
from wrap.backends.fellowship import FellowshipBackend, MACHINE_BLOCK_RE, state_from_payload
from wrap.backends.compare import goals_of
r = json.load(open(sys.argv[1]))
f = FellowshipBackend(os.environ["ACDC_FSP"], dict(os.environ, FSP_MACHINE="1"))
s = aida_kernel.Kernel().session()
def both(c):
    out = f.request(c); b = MACHINE_BLOCK_RE.findall(out)
    return (state_from_payload(b[-1].strip()) if b else {}), state_from_payload(s.request(c))
for c in r["prologue"]: both(c)
quiet = False
for i, c in enumerate(r["script"]):
    fs, ks = both(c)
    if c.startswith("machine quiet"): quiet = c == "machine quiet on."
    if quiet:
        fs, ks = both("machine quiet off."); both("machine quiet on.")
    fg, kg = goals_of(fs), goals_of(ks)
    same = fg == kg and fs.get("errors") == ks.get("errors") and fs.get("mode") == ks.get("mode")
    print(i, c, "| same" if same else "| DIFFER")
    if not same:
        print("   F:", fs.get("mode"), fs.get("errors"), [(g["meta"], g["side"], g["active-prop"], sorted(g["env"])) for g in fg])
        print("   K:", ks.get("mode"), ks.get("errors"), [(g["meta"], g["side"], g["active-prop"], sorted(g["env"])) for g in kg])
        if i > 30: break
f.close()
