"""Plan item 37, reviewer: what the audit says of certificates on which the kernel and
Fellowship differ by the author's decision."""
import os, sys
from pathlib import Path
sys.path.insert(0, os.getcwd())
import aida_kernel
from wrap.audit.kernel import check_accepted, check_refused
def kernel_verdict(text):
    text = "".join(l for l in text.splitlines(True) if not l.startswith("verdict "))
    verdict, sites = aida_kernel.check_direct(text)
    return text + f"verdict {verdict}\n" + "".join(f"site {s}\n" for s in sites), verdict
for path in sys.argv[1:]:
    cert, verdict = kernel_verdict(Path(path).read_text())
    o = (check_accepted if verdict.startswith("accepted") else check_refused)({"certificate": cert, "source": "probe"}, 120)
    print(f"{Path(path).name}: kernel {verdict} | audit {o.verdict} | {o.summary[:300]}")
    print("   parts:", o.details.get("parts"))
