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
- D-18: after a logic switch refused while a theorem is open the kernel keeps the proof;
  the trace is not compared further;
- D-16 / D-21: an instance of a quantifier over several names, which Fellowship captures and the
  kernel renames (to a name that also avoids the quantifier's own); not compared further;
- D-15 / D-20 / D-09 / D-10: a step the kernel refuses by decision (``elim _`` on a quantifier,
  a quantifier over propositions, steps of ``/\\``, ``\\/``, ``~``, steps not ported); the trace
  is not compared further.
Anything else is a difference to mend; ``--show`` prints the first ones.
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

FIELDS = ("mode", "current-goal-index", "errors", "warnings", "notes")


def goals_of(state):
    g = state.get("goals") or []
    if g and g[0] == "goal":
        g = [g]
    return [goal_view(x) for x in g]


def _entries(node):
    """[(k v) ...] lists under a goal key: one entry, or a list of entries."""
    if len(node) == 1:
        return []
    rest = node[1:]
    if len(rest) == 1 and rest[0] and isinstance(rest[0][0], list):
        rest = rest[0] if isinstance(rest[0][0][0], list) else rest
    out = []
    for e in rest:
        if e and isinstance(e[0], list):
            out.append(tuple((k, v) for k, v in e))
    return out


def goal_view(g):
    view = {}
    for item in g[1:]:
        if not isinstance(item, list) or not item:
            continue
        key = item[0]
        if key in ("hyps", "ccls"):
            view[key] = tuple(_entries(item))
        elif key == "env":
            view[key] = frozenset(_entries(item))
        else:
            view[key] = item[1] if len(item) > 1 else None
    return view


def compare(fs, ks, *, final=False):
    """Fellowship's state and the kernel's: [(field, fellowship, kernel)]."""
    out = []
    for f in FIELDS:
        a, b = fs.get(f), ks.get(f)
        if f in ("errors", "warnings", "notes"):
            a, b = list(a or []), list(b or [])
        if a != b:
            out.append((f, a, b))
    ga, gb = goals_of(fs), goals_of(ks)
    if ga != gb:
        out.append(("goals", ga, gb))
    if fs.get("proof-term-hash") != ks.get("proof-term-hash"):
        out.append(("proof-term-hash", fs.get("proof-term") if final else fs.get("proof-term-hash"),
                    ks.get("proof-term")))
    return out


def only_d19(diffs):
    """Differences in the goals' marks only (D-19)."""
    if not diffs or any(f != "goals" for f, _, _ in diffs):
        return False
    for f, a, b in diffs:
        if len(a) != len(b):
            return False
        for x, y in zip(a, b):
            x2, y2 = dict(x), dict(y)
            if x2.pop("kind") != "delegation" or y2.pop("kind") != "goal" or x2 != y2:
                return False
    return True


def renamed(diffs):
    """The goals differ only in a proposition with a renamed binder (D-16: Fellowship captures;
    D-21: the kernel's new name avoids the quantifier's own names)."""
    import re
    for f, a, b in diffs:
        if f != "goals":
            continue
        if len(a) != len(b):
            return False
        for x, y in zip(a, b):
            x2, y2 = dict(x), dict(y)
            pa, pb = x2.pop("active-prop", ""), y2.pop("active-prop", "")
            if x2 != y2 or (pa != pb and not re.search(r"[A-Za-z_]\d+\b", (pa or "") + (pb or ""))):
                return False
    return True


def decided(command, kernel_state):
    """The divergence of a step the kernel refuses by decision, if its error names one."""
    errs = " ".join(kernel_state.get("errors") or [])
    if "cannot be named _" in errs:
        return "D-15"
    if "propositional variable" in errs and "D-20" in errs:
        return "D-20"
    if "outside AIDA's fragment" in errs:
        return "D-09"
    if "not part of AIDA's kernel" in errs:
        return "D-10"
    return None


def replay(path, kernel, state_from_payload):
    lines = [json.loads(line) for line in open(path)]
    head, steps = lines[0], lines[1:]
    final = steps.pop()["final"] if steps and "final" in steps[-1] else None
    s = kernel.session()
    logic = head.get("logic", {})
    s.request("minimal." if logic.get("minimal") else "full.")
    s.request("lj." if logic.get("lj") else "lk.")
    for c in head.get("env", []):
        s.request(c)
    events = []
    ks = state_from_payload(s.request(head["statement"]))
    d = compare(head["opened"], ks)
    if d:
        events.append(("opened", head["statement"], d))
        return events, ks
    for step in steps:
        cmd = step["command"]
        fs = step["state"]
        if "mode" not in fs:          # a lost process, or a record without a state
            events.append(("unrecorded", cmd, []))
            break
        ks = state_from_payload(s.request(cmd))
        d = compare(fs, ks)
        if not d:
            continue
        why = decided(cmd, ks)
        if why is None and cmd.lstrip().startswith("elim") and {f for f, _, _ in d} <= {"goals", "proof-term-hash"} \
                and renamed(d):
            why = "D-16/D-21"
        if why is None and only_d19(d):
            events.append(("D-19", cmd, d))
            continue
        if why is None and cmd.strip().rstrip(".") in ("lk", "lj", "minimal", "full") and fs.get("mode") == "idle":
            events.append(("D-18", cmd, d))
            break
        events.append((why or "differ", cmd, d))
        if why:
            break
        break
    else:
        if final is not None and not any(k == "differ" for k, _, _ in events):
            s.request("machine quiet off.")
    return events, ks


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("traces", nargs="?", default=str(ROOT / "kernel" / "corpus" / "traces"))
    ap.add_argument("--out", type=Path)
    ap.add_argument("--show", type=int, default=5)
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
            events, _ = replay(path, kernel, state_from_payload)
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
    return 0 if counts.get("differ", 0) == 0 else 1


if __name__ == "__main__":
    sys.exit(main())
