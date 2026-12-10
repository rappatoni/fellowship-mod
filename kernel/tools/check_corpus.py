"""Check every certificate, including legacy recordings, with aida-kernel check.

Legacy recordings predate the optional M3 fields. Derive only those fields from
the source directives and trace; preserve every existing line and require
previously populated fields to match the independent derivation.
"""

import argparse
import collections
import hashlib
import json
from pathlib import Path
import subprocess
import tempfile

import trace_to_cert


def check_corpus(binary, corpus, jobs_log):
    index = {
        r["id"]: r
        for r in map(json.loads, (corpus / "index.jsonl").read_text().splitlines())
    }
    counts = collections.Counter()
    decided = {}
    for line in (corpus / "decided-divergences.txt").read_text().splitlines():
        if line.strip() and not line.startswith("#"):
            cid, field, value = line.split(None, 2)
            decided[cid] = f"{field} {value.strip()}"
    with tempfile.TemporaryDirectory() as temp, jobs_log.open("w") as log:
        log.write(f"kernel SHA-256 {hashlib.sha256(binary.read_bytes()).hexdigest()}\n")
        pending = []

        def check_files():
            p = subprocess.run(
                [binary, "check", "--recorded", *pending],
                text=True,
                capture_output=True,
            )
            log.write(p.stdout + p.stderr)
            for line in p.stdout.splitlines():
                verdict = line.split(": ", 1)[-1]
                category = (
                    "outside fragment"
                    if verdict.startswith("outside")
                    else "listed divergence of the environment"
                    if verdict.startswith("environment refused")
                    else "listed divergence"
                    if ", divergence " in verdict or "divergence D-" in verdict
                    else "agreement"
                )
                counts[category] += 1
            if p.returncode:
                raise RuntimeError(p.stderr.strip())
            pending.clear()

        certs = sorted((corpus / "certs").glob("*.cert"))
        if {c.stem for c in certs} != set(index):
            raise ValueError("the certificate set differs from the corpus index")
        for cert in certs:
            text = cert.read_text()
            lines = text.splitlines()
            sources = index[cert.stem].get("corpus_src", [])
            # These decisions apply to the trace's first unported elim and to
            # marked divergences only. All other terms need no supplemental fields.
            if (
                "/\\" in text
                or "\\/" in text
                or "\ndivergence " in text
                or "\nfragment " in text
            ):
                trace = corpus / "traces" / (cert.stem + ".jsonl")
                with trace.open() as f:
                    header = json.loads(next(f))
                    rows = [json.loads(row) for row in f]
                extra = []
                found = trace_to_cert.divergence_of(header, sources)
                if found:
                    extra.extend(found[3])
                outside = trace_to_cert.outside_elimination(header, rows[:-1])
                if outside and "verdict refused Outside_fragment" not in text:
                    extra.append(outside)
                present = [
                    v
                    for v in lines
                    if v.startswith(("term-site-prop ", "term-verdict ", "fragment "))
                ]
                if set(present) - set(extra):
                    raise ValueError(
                        f"{cert}: metadata disagrees with trace/source: {present}, {extra}"
                    )
                missing = [line for line in extra if line not in present]
                if missing:
                    cert = Path(temp) / cert.name
                    cert.write_text(
                        text.rstrip("\n") + "\n" + "\n".join(missing) + "\n"
                    )
            if cert.stem in decided:
                field = decided[cert.stem]
                copy = Path(temp) / cert.name
                copy.write_text(text.rstrip("\n") + f"\n{field}\n")
                cert, text = copy, copy.read_text()
            declarations = [v.strip() for v in lines if v.startswith(("declare ", "deny "))]
            statement = next(v for v in lines if v.startswith("statement "))
            env_div = trace_to_cert.environment_divergence(declarations, statement)
            if env_div and "\nenvironment-divergence " not in text:
                copy = Path(temp) / cert.name
                copy.write_text(text.rstrip("\n") + f"\nenvironment-divergence {env_div}\n")
                cert = copy
            pending.append(cert)
            if len(pending) == 8:
                check_files()
        if pending:
            check_files()
    print(f"{sum(counts.values())} certificates: {dict(counts)}", flush=True)


if __name__ == "__main__":
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("binary", type=Path)
    ap.add_argument("corpus", type=Path)
    ap.add_argument("--log", required=True, type=Path)
    args = ap.parse_args()
    check_corpus(args.binary.resolve(), args.corpus, args.log)
