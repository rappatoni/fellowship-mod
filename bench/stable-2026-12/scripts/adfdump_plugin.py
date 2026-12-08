"""pytest plugin: write every distinct ADF AIDA hands to adf-bdd into
ADFDUMP_DIR as <sha1>.adf, and append the requested mode to modes.jsonl.
Results unchanged: the original solver call still runs."""
import hashlib, json, os

DIR = os.environ["ADFDUMP_DIR"]

def pytest_configure(config):
    from core.comp import oracle
    import core.comp.adf_label as al
    original = oracle.run_adf_bdd

    def wrapped(adf, mode="grounded", binary=None):
        if adf.statements:
            text, _ = oracle.diamond_export(adf)
            h = hashlib.sha1(text.encode()).hexdigest()[:16]
            path = os.path.join(DIR, h + ".adf")
            if not os.path.exists(path):
                with open(path + ".tmp%d" % os.getpid(), "w") as fh:
                    fh.write(text)
                os.replace(path + ".tmp%d" % os.getpid(), path)
            with open(os.path.join(DIR, "modes.%d.jsonl" % os.getpid()), "a") as fh:
                fh.write(json.dumps({"h": h, "mode": mode, "n": len(adf.statements)}) + "\n")
        return original(adf, mode, binary)

    oracle.run_adf_bdd = wrapped
    if getattr(al, "run_adf_bdd", None) is original:
        al.run_adf_bdd = wrapped
