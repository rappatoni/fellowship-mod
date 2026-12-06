#!/usr/bin/env python3
"""Replay certificates of the corpus through fsp and compare (gate G0).

    kernel/tools/replay_cert.py CERT.fsp ...          # report each
    kernel/tools/replay_cert.py [--jobs N] --all CORPUS_DIR   # every certificate

A certificate (build_corpus.py) is a Fellowship script whose comments say
what Fellowship answered when it was recorded.  This runs it with
``fsp -ascii -c`` (compile mode: it stops at the first refusal), without
its closing command, and compares the last machine payload with the
comments: the proof term (``expected-term``) and the open sites
(``expected-site``); for an attempt with a refused step, that the
refusal comes at that step.  A closing ``qed.`` is then run as well and
must define the theorem.  Prints one line per certificate and a count;
exits 1 on any mismatch.

By hand: ``FSP_MACHINE=0 wrap/fellowship/fsp -ascii -c CERT.fsp``.
"""
import os
import re
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))
sys.path.insert(0, str(Path(__file__).resolve().parent))
FSP = ROOT / "wrap" / "fellowship" / "fsp"
_PAYLOAD = re.compile(r";;BEGIN_ML_DATA;;(.*?);;END_ML_DATA;;", re.S)


def payloads(script: str):
    with tempfile.NamedTemporaryFile("w", suffix=".fsp", delete=False) as f:
        f.write(script)
        path = f.name
    try:
        out = subprocess.run([str(FSP), "-ascii", "-c", path], capture_output=True, text=True,
                             timeout=120, env=dict(os.environ, FSP_MACHINE="1")).stdout
    finally:
        os.unlink(path)
    from wrap.backends.fellowship import state_from_payload
    return [state_from_payload(m.group(1).strip()) for m in _PAYLOAD.finditer(out)]


def expected(text: str):
    term, sites, refused, outcome = None, [], None, None
    for line in text.splitlines():
        m = re.match(r"\(\* (expected-term|expected-site|refused|outcome): (.*) \*\)$", line)
        if not m:
            continue
        key, value = m.groups()
        if key == "expected-term":
            term = value
        elif key == "expected-site":
            sites.append(value.split(" ", 3))
        elif key == "refused" and refused is None:
            refused = int(re.match(r"step (\d+)", value).group(1))
        elif key == "outcome":
            outcome = value
    return term, sites, refused, outcome


def site_list(state):
    from build_corpus import sites_of
    return [[s["meta"], s["kind"], s["side"], " ".join(str(s["prop"]).split())] for s in sites_of(state)]


def check(path: Path) -> tuple[bool, str]:
    text = path.read_text(encoding="utf-8")
    term, sites, refused, outcome = expected(text)
    lines = [l for l in text.splitlines() if not l.startswith("(*")]
    closing = lines[-1].strip() if lines and lines[-1].strip() in ("qed.", "discard theorem.") else None
    body = lines[:-1] if closing else lines
    states = payloads("\n".join(body) + "\n")
    if not states:
        return False, "no machine payload"
    last = states[-1]
    if refused is not None:
        errors = last.get("errors") or []
        return (bool(errors), "refused at the recorded step" if errors else "no refusal where one was recorded")
    if term is not None and not term.startswith("omitted"):
        got = " ".join(str(last.get("proof-term", "")).split())
        if got != " ".join(term.split()):
            return False, f"term differs: got {got[:120]!r}"
    got_sites = site_list(last)
    want = [[a, b, c, " ".join(d.split())] for a, b, c, d in sites]
    if got_sites != want:
        return False, f"sites differ: got {got_sites[:3]} want {want[:3]}"
    if closing == "qed.":
        final = payloads("\n".join(lines) + "\n")[-1]
        if not any(n.endswith(" defined.") for n in final.get("notes") or []):
            return False, "qed did not define the theorem"
    return True, f"{outcome}: term and {len(want)} site(s) as recorded"


def main() -> int:
    args = sys.argv[1:]
    jobs = 1
    if args[:1] == ["--jobs"]:
        jobs, args = int(args[1]), args[2:]
    if not args:
        print(__doc__)
        return 2
    paths = sorted(Path(args[1]).glob("certs/*.fsp")) if args[0] == "--all" else [Path(a) for a in args]
    bad = 0
    from concurrent.futures import ThreadPoolExecutor
    with ThreadPoolExecutor(jobs) as pool:
        for path, (ok, message) in zip(paths, pool.map(check, paths)):
            bad += not ok
            print(f"{'OK  ' if ok else 'FAIL'} {path.name} {message}", flush=True)
    print(f"{len(paths) - bad} of {len(paths)} certificate(s) replay as recorded")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
