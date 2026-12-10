"""Gate G7, reviewer: what the audit of one large accepted certificate costs (time, memory of
its largest child process).  The certificate is the benchmark term (44,969 nodes, 2,045 sites)."""
import gzip, os, resource, sys, time
sys.path.insert(0, os.getcwd())
from wrap.audit.kernel import check_accepted
cert = gzip.open("bench/kernel-2026-12/doubled-chain-k9.cert.gz", "rt").read()
print("verdict line:", [l for l in cert.splitlines() if l.startswith("verdict ")][:1], "; characters:", len(cert))
t = time.time()
o = check_accepted({"certificate": cert, "source": "probe"}, float(os.environ.get("ACDC_AUDIT_TIMEOUT", "300")))
print(o.verdict, "|", o.summary[:400])
print("seconds %.1f; largest child process %.0f MB" % (time.time() - t, resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss / 1e6))
