"""Replay the recorded step traces through the kernel's proof-state engine (kernel/PLAN.md M7).

    .venv/bin/python kernel/tools/replay_engine.py [TRACES_DIR] [--out REPORT.jsonl] [--show N]

Each trace (``kernel/corpus/traces/*.jsonl``, written by ``kernel/tools/build_corpus.py``) holds
the logic and the environment a proof attempt was opened in, the statement, Fellowship's state
after opening it, every command sent with the state Fellowship returned, and the last full
state.  A fresh ``aida_kernel.Session`` receives the same commands; its payload, read by the
wrapper's own reader (``state_from_payload``), is compared field by field with Fellowship's:
mode, focus, the goals (number, mark, side, proposition, hypotheses, conclusions, variables as
a set: SPEC Part B, amendment 10), the hash of the printed term (and the term itself in the
last state), errors, warnings and notes.

A difference is counted under the divergence that explains it, when one does:
- D-19: a goal made below a delegated goal is an obligation in the kernel, a delegation in
  Fellowship's payload (the mark only);
- D-18: after a logic switch refused while a theorem is open the kernel keeps the proof; the
  comparison drops it as Fellowship did and goes on (``wrap/backends/compare.Comparison``);
- D-16 / D-21: an instance of a quantifier which Fellowship captures (several names) or renames
  to another name of the quantifier, filed only when both new goals are the instances predicted
  (``aida_kernel.instances``); not compared further;
- D-15 / D-20 / D-09 / D-10: a step the kernel refuses by decision (``elim _`` on a quantifier,
  a quantifier over propositions, steps of ``/\\``, ``\\/``, ``~``, steps not ported); the trace
  is not compared further.
Anything else is a difference to mend; ``--show`` prints the first ones.

``--trees`` (plan item 34 c): after every command the engine's tree of the term it holds
(``Session.term_tree()``, kernel/PLAN.md 4.4) is compared with the wrapper grammar's reading of
the term it printed (``parse_wrapper_tree``, as ``Argument`` read it before); the counts are
printed and a difference fails the run.
AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import argparse
import collections
import glob
import json
import os
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))

from wrap.backends.compare import OUT_OF_STEP, Comparison, classify  # noqa: E402


TREES = collections.Counter()
TREE_DIFFS: list = []


def compare_tree(session, payload_state, where) -> None:
    """The engine's tree of its term against the reading of the term it printed."""
    import aida_kernel
    from core.dc.argument import Argument
    text = payload_state.get("proof-term")
    if not text:
        return
    text = Argument._normalize_pt_to_unicode(text.strip('"'))
    start = "context" if text.startswith(("μ'", ";:'")) else "term"
    try:
        read = aida_kernel.parse_wrapper_tree(text, start)
    except ValueError as e:
        read = ("unread", str(e))
    handle = session.term_tree()
    if handle is None and text == "?1":
        TREES["no proof shown"] += 1          # idle: the payload prints ?1 and holds no proof
        return
    try:
        built = handle.tuples() if handle is not None else ("no tree",)
    except ValueError as e:
        built = ("unread", str(e))
    if read[0] == built[0] == "unread":
        TREES["unread by both"] += 1           # the wrapper cannot read the term either way
    elif read == built:
        TREES["same"] += 1
    else:
        TREES["differ"] += 1
        TREE_DIFFS.append((where, text, repr(read)[:600], repr(built)[:600]))


def replay(path, kernel, state_from_payload, trees=False):
    lines = [json.loads(line) for line in open(path)]
    head, steps = lines[0], lines[1:]
    if steps and "final" in steps[-1]:
        steps.pop()                   # the last full state: its hash is the last step's
    s = kernel.session()
    logic = head.get("logic", {})
    s.request("minimal." if logic.get("minimal") else "full.")
    s.request("lj." if logic.get("lj") else "lk.")
    for c in head.get("env", []):
        s.request(c)
    events = []
    ks = state_from_payload(s.request(head["statement"]))
    verdict, d = classify(head["statement"], head["opened"], ks)
    if verdict != "same":
        events.append(("opened", head["statement"], d))
        return events, ks
    import aida_kernel
    cmp = Comparison(send_kernel=s.request, instances=aida_kernel.instances)
    cmp.before = head["opened"]
    for step in steps:
        cmd = step["command"]
        fs = step["state"]
        if "mode" not in fs:          # a lost process, or a record without a state
            events.append(("unrecorded", cmd, []))
            break
        ks = state_from_payload(s.request(cmd))
        if trees:
            compare_tree(s, ks, (os.path.basename(path), cmd))
        verdict, d = cmp.step(cmd, fs, ks)
        if verdict == "same":
            continue
        events.append((verdict, cmd, d))
        if verdict in OUT_OF_STEP:
            break
    return events, ks


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("traces", nargs="?", default=str(ROOT / "kernel" / "corpus" / "traces"))
    ap.add_argument("--out", type=Path)
    ap.add_argument("--show", type=int, default=5)
    ap.add_argument("--trees", action="store_true", help="compare the engine's trees (plan item 34 c)")
    args = ap.parse_args(argv)
    import aida_kernel
    from wrap.backends.fellowship import state_from_payload
    kernel = aida_kernel.Kernel()
    counts = collections.Counter()
    shown = 0
    out = args.out.open("w") if args.out else None
    files = sorted(glob.glob(os.path.join(args.traces, "*.jsonl")))
    for path in files:
        try:
            events, _ = replay(path, kernel, state_from_payload, args.trees)
        except Exception as e:                           # a crash of the replay is a difference
            events = [("crash", "", [("exception", repr(e), None)])]
        kinds = {k for k, _, _ in events}
        verdict = ("differ" if kinds & {"differ", "opened", "crash"} else
                   "+".join(sorted(kinds)) if kinds else "same")
        counts[verdict] += 1
        if out:
            out.write(json.dumps({"trace": os.path.basename(path), "verdict": verdict,
                                  "events": [(k, c, [(f, repr(a)[:300], repr(b)[:300]) for f, a, b in d])
                                             for k, c, d in events]}) + "\n")
        if verdict == "differ" and shown < args.show:
            shown += 1
            print(f"--- {os.path.basename(path)}")
            for k, c, d in events:
                print(f"  [{k}] {c}")
                for f, a, b in d:
                    print(f"     {f}:\n       fellowship {str(a)[:400]}\n       kernel     {str(b)[:400]}")
    print(f"{len(files)} traces:", dict(counts.most_common()))
    if args.trees:
        print("trees:", dict(TREES.most_common()))
        for where, text, read, built in TREE_DIFFS[:args.show]:
            print(f"--- tree {where}\n  printed {text[:400]}\n  read    {read}\n  built   {built}")
        if out:
            for where, text, read, built in TREE_DIFFS:
                out.write(json.dumps({"tree": where, "printed": text, "read": read, "built": built}) + "\n")
    return 0 if counts.get("differ", 0) == 0 and TREES.get("differ", 0) == 0 else 1


if __name__ == "__main__":
    sys.exit(main())
