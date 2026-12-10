#!/usr/bin/env python3
"""Replay certificates of the corpus through Fellowship and compare (gates G0, G1).

    kernel/tools/replay_cert.py [--jobs N] [--fsp PATH] [--compile] CORPUS_DIR [ID ...]

Default (session replay): each attempt is replayed over a fresh Fellowship
session, command by command, from its step trace (``traces/<id>.jsonl``):
the logic, the environment, the statement, then every command.  The state
Fellowship returns after each command is compared with the recorded one,
field by field (mode, focused goal, goals with their hypotheses,
conclusions and variables, the term or its hash, errors, warnings, notes).
A refusal is therefore checked at its step with its message, and so is
everything before and after it, also for an attempt that goes on after a
refusal.

``--compile``: the by-hand path.  Runs ``fsp -ascii -c`` on the certificate
(``certs/<id>.fsp``) and compares the last machine payload with the
certificate's comments: for an attempt with a refusal, that the first
refusal comes at the recorded step with the recorded message and that the
term before it is the recorded one; otherwise the term and the sites, and
that a closing ``qed.`` defines the theorem.  Compile mode stops at the
first refusal, so an attempt that goes on after one is reported as
"NOT REPLAYED", not as OK.

Runs this checkout's reference fsp (kernel/tools/reference.py) and prints
its SHA-256; exits 1 on any mismatch.
"""
import argparse
import json
import os
import re
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))
sys.path.insert(0, str(Path(__file__).resolve().parent))
import reference  # noqa: E402

_PAYLOAD = re.compile(r";;BEGIN_ML_DATA;;(.*?);;END_ML_DATA;;", re.S)
FIELDS = ("mode", "current-goal-index", "goals", "proof-term", "proof-term-hash", "errors", "warnings", "notes")


# -- session replay --------------------------------------------------------------

def compare(recorded: dict, got: dict):
    """The first field of a recorded state that the replayed state does not
    have the same, as a message; None when they agree."""
    for field in FIELDS:
        if field not in recorded:
            continue
        if recorded[field] != got.get(field):
            return f"{field}: recorded {str(recorded[field])[:160]!r}, got {str(got.get(field))[:160]!r}"
    return None


def session_replay(corpus: Path, cid: str, fsp: Path):
    from wrap.backends.fellowship import FellowshipBackend
    from wrap.backends.base import ProverError
    lines = (corpus / "traces" / f"{cid}.jsonl").read_text(encoding="utf-8").splitlines()
    header, steps = json.loads(lines[0]), [json.loads(l) for l in lines[1:-1]]
    env = {k: v for k, v in os.environ.items() if k != "ACDC_RECORD"}
    env.update(FSP_MACHINE="1", ACDC_FSP=str(fsp))
    backend = FellowshipBackend(str(fsp), env)
    try:
        def send(command: str) -> dict:
            return backend.state_of(backend.request(command), command_for_error=command)
        send("lj." if header["logic"]["lj"] else "lk.")
        send("minimal." if header["logic"]["minimal"] else "full.")
        for line in header["env"]:
            state = send(line)
            if state.get("errors"):
                return "FAIL", f"environment `{line}` refused: {state['errors'][0]}"
        difference = compare(header.get("opened") or {}, send(header["statement"]))
        if difference:
            return "FAIL", f"statement: {difference}"
        refusals = 0
        for i, step in enumerate(steps, 1):
            if step["state"].get("lost"):
                # Fellowship ended on this command when it was recorded
                try:
                    send(step["command"])
                except ProverError:
                    return "OK", f"{i} step(s) as recorded; Fellowship ends at step {i}, as recorded"
                return "FAIL", f"step {i} `{step['command']}`: Fellowship answered; it ended when recorded"
            difference = compare(step["state"], send(step["command"]))
            if difference:
                return "FAIL", f"step {i} `{step['command']}`: {difference}"
            refusals += bool(step["state"].get("errors"))
        return "OK", f"{len(steps)} step(s) as recorded, {refusals} refusal(s) among them"
    except ProverError as e:
        return "FAIL", f"session lost: {e}"
    finally:
        backend.close()


# -- compile mode (the by-hand path) -----------------------------------------------

def payloads(script: str, fsp: Path):
    from wrap.backends.fellowship import state_from_payload
    with tempfile.NamedTemporaryFile("w", suffix=".fsp", delete=False) as f:
        f.write(script)
        path = f.name
    try:
        out = subprocess.run([str(fsp), "-ascii", "-c", path], capture_output=True, text=True,
                             timeout=120, env=dict(os.environ, FSP_MACHINE="1")).stdout
    finally:
        os.unlink(path)
    return [state_from_payload(m.group(1).strip()) for m in _PAYLOAD.finditer(out)]


def expected(text: str):
    term, sites, refusals, outcome = None, [], [], None
    for line in text.splitlines():
        m = re.match(r"\(\* (expected-term|expected-site|refused|outcome): (.*) \*\)$", line)
        if not m:
            continue
        key, value = m.groups()
        if key == "expected-term":
            term = value
        elif key == "expected-site":
            sites.append(value.split(" ", 3))
        elif key == "refused":
            r = re.match(r"step (\d+) `(.*)`: (.*)$", value)
            refusals.append((int(r.group(1)), r.group(2), r.group(3)))
        elif key == "outcome":
            outcome = value
    return term, sites, refusals, outcome


def site_list(state):
    from build_corpus import sites_of
    return [[s["meta"], s["kind"], s["side"], " ".join(str(s["prop"]).split())] for s in sites_of(state)]


def compile_replay(corpus: Path, cid: str, fsp: Path):
    text = (corpus / "certs" / f"{cid}.fsp").read_text(encoding="utf-8")
    term, sites, refusals, outcome = expected(text)
    commands = [l for l in text.splitlines() if not l.startswith("(*")]
    trace = (corpus / "traces" / f"{cid}.jsonl").read_text(encoding="utf-8").splitlines()
    steps = [json.loads(l) for l in trace[1:-1]]
    if refusals:
        step, command, message = refusals[0]
        later = [s for s in steps[step:] if not s["command"].startswith(("discard ", "machine "))]
        if later:
            return "NOT REPLAYED", "goes on after a refusal; compile mode stops there (session replay checks it)"
        states = payloads("\n".join(commands) + "\n", fsp)
        last = states[-1] if states else {}
        errors = last.get("errors") or []
        if not any(message in e for e in errors):
            return "FAIL", f"no refusal {message!r} at step {step} `{command}` (got {errors[:1]})"
        before = steps[step - 2]["state"] if step >= 2 else None
        if before is not None and before.get("proof-term-hash") not in (None, last.get("proof-term-hash")):
            return "FAIL", "the term before the refusal differs"
        return "OK", f"refused at step {step} `{command}` with the recorded message; term before it as recorded"
    body = commands[:-1] if commands and commands[-1] == "qed." else commands
    states = payloads("\n".join(body) + "\n", fsp)
    if not states:
        return "FAIL", "no machine payload"
    last = states[-1]
    if term is not None and not term.startswith("omitted"):
        if " ".join(str(last.get("proof-term", "")).split()) != " ".join(term.split()):
            return "FAIL", f"term differs: got {str(last.get('proof-term'))[:120]!r}"
    want = [[a, b, c, " ".join(d.split())] for a, b, c, d in sites]
    if site_list(last) != want:
        return "FAIL", f"sites differ: got {site_list(last)[:3]} want {want[:3]}"
    if commands and commands[-1] == "qed.":
        final = payloads("\n".join(commands) + "\n", fsp)[-1]
        if not any(n.endswith(" defined.") for n in final.get("notes") or []):
            return "FAIL", "qed did not define the theorem"
    return "OK", f"{outcome}: term and {len(want)} site(s) as recorded"


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("corpus", type=Path)
    ap.add_argument("ids", nargs="*")
    ap.add_argument("--jobs", type=int, default=1)
    ap.add_argument("--compile", action="store_true", help="the by-hand path: fsp -c on the certificate")
    reference.add_argument(ap)
    args = ap.parse_args()
    try:
        fsp, digest, is_reference = reference.resolve(args.fsp)
    except reference.NotTheReference as e:
        print(e, file=sys.stderr)
        return 1
    print(reference.describe(fsp, digest, is_reference), flush=True)
    ids = args.ids or sorted(p.stem for p in (args.corpus / "certs").glob("*.fsp"))
    run = compile_replay if args.compile else session_replay
    counts = {}
    with ThreadPoolExecutor(args.jobs) as pool:
        for cid, (status, message) in zip(ids, pool.map(lambda c: run(args.corpus, c, fsp), ids)):
            counts[status] = counts.get(status, 0) + 1
            print(f"{status:12s} {cid} {message}", flush=True)
    summary = ", ".join(f"{n} {s}" for s, n in sorted(counts.items()))
    print(f"{len(ids)} certificate(s) ({'compile mode' if args.compile else 'session replay'}): {summary}; "
          f"{reference.describe(fsp, digest, is_reference)}")
    return 1 if counts.get("FAIL") else 0


if __name__ == "__main__":
    sys.exit(main())
