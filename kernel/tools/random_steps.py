"""Random step sequences, Fellowship against the kernel's proof-state engine (kernel/PLAN.md M7;
plan item 30: sequences that go wrong).

    .venv/bin/python kernel/tools/random_steps.py [--seeds 0:2000] [--steps 30] [--out RUN.jsonl]

For each seed: a random logic, environment and statement (a theorem or an antitheorem over
`A`, `B`, `C`, predicates of one sort `N`, implication, subtraction, `true`, `false` and
quantifiers over `N`), then random commands - steps with right, wrong or missing arguments,
binders that clash, are affine or fresh, witnesses of the right and the wrong sort, `next`,
`prev`, `qed` with and without arguments, instructions inside the proof, late logic switches,
`machine quiet` and syntactically invalid commands.  The same commands go to one Fellowship process (FellowshipBackend, as the
wrapper starts it) and to one engine session; after each command the two states are compared
(``wrap/backends/compare.Comparison``).  While ``machine quiet`` is on, a probe (``machine quiet
off.`` and ``on.`` again, which change no state) shows both full states after every command.  A
D-19 difference (a mark) and D-18 (a logic switch inside a proof; the kernel's proof is then
dropped as Fellowship's was) are counted and the seed goes on; D-16/D-21 is filed only by an exact
prediction of both instances; at any other difference the seed stops, under the divergence that
explains it, or printed as unexplained (the run then fails).  Quantifiers over `bool`
are left out (Fellowship ends its process on some of them, D-07; D-20 is the kernel's decision).
AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import argparse
import collections
import json
import os
import random
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))

ATOMS = ["A", "B", "C", "true", "false", "P[c]", "P[d]", "Q[c]", "R[c][d]"]
BINDERS = ["x", "y", "z", "h", "k", "w", "c", "A", "_", "ax0", "x2"]
TERMS = ["c", "d", "f c", "x", "y", "A", "f", "e"]


def prop(rng, depth, bound=()):
    if depth <= 0 or rng.random() < 0.25:
        if bound and rng.random() < 0.5:
            v = rng.choice(bound)
            return rng.choice([f"P[{v}]", f"Q[{v}]", f"R[{v}][c]", f"R[c][{v}]"])
        return rng.choice(ATOMS)
    k = rng.random()
    if k < 0.45:
        return f"({prop(rng, depth - 1, bound)} -> {prop(rng, depth - 1, bound)})"
    if k < 0.6:
        return f"({prop(rng, depth - 1, bound)} - {prop(rng, depth - 1, bound)})"
    # several names in one quantifier now and then: a step on them is D-02, which ends the seed
    names = rng.choices([["x"], ["y"], ["x", "y"], ["c"], ["x", "x"]], weights=[30, 30, 3, 30, 2])[0]
    q = rng.choice(["forall", "exists"])
    return f"({q} {','.join(names)}:N, {prop(rng, depth - 1, tuple(bound) + tuple(names))})"


def environment(rng):
    logic = rng.choice(["lk", "lj"])
    minimal = rng.random() < 0.2
    env = ["declare N : type.", "declare c, d : N.", "declare f : N -> N.", "declare P, Q : N -> bool.",
           "declare R : N -> N -> bool.", "declare A, B, C : bool."]
    for i in range(rng.randint(0, 3)):
        env.append(f"declare ax{i} : ({prop(rng, 2)}).")
    for i in range(rng.randint(0, 2)):
        env.append(f"deny dn{i} : ({prop(rng, 2)}).")
    return logic, minimal, env


def command(rng, side=None):
    """A random command; ``side``: the focused goal's (``rhs`` a proof goal, ``lhs`` a refutation
    goal), so that `axiom` closes proof goals and `moxia` refutation goals, the other one now
    and then to test its refusal (D-11, decided by the author 2026-12-09; P37 review,
    condition 4)."""
    k = rng.random()
    name = rng.choice(BINDERS + ["ax0", "dn0", "thesis", "nonsense"])
    if k < 0.28:
        step = "axiom" if (side == "rhs") == (rng.random() < 0.99) else "moxia"
        if side is None:
            step = "axiom" if k < 0.18 else "moxia"
        return rng.choice([f"{step}.", f"{step} {name}.", f"{step} {name} {name}."])
    if k < 0.40:
        return rng.choice([f"cut ({prop(rng, 1)}) {rng.choice(BINDERS)}.", "cut.", f"cut {name}.",
                           f"cut ({prop(rng, 1)})."])
    if k < 0.70:
        return rng.choice(["elim.", f"elim {rng.choice(BINDERS)}.", f"elim [{rng.choice(TERMS)}].",
                           "elim x y.", f"elim [{rng.choice(TERMS)}] [c]."])
    if k < 0.76:
        return rng.choice(["by default.", "by default x.", "idtac.", "idtac y."])
    if k < 0.86:
        return rng.choice(["next.", "prev.", "next x."])
    if k < 0.93:
        return rng.choice(["qed.", "qed t.", "discard theorem."])
    return rng.choice(["declare Z : bool.", f"deny dz : ({prop(rng, 1)}).", "theorem t2 : (A).", "lk.", "lj.",
                       "machine quiet on.", "machine quiet off.", "theorem all : (A).", "theorem minimal : (A)."])


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--seeds", default="0:500")
    ap.add_argument("--steps", type=int, default=30)
    ap.add_argument("--out", type=Path)
    ap.add_argument("--show", type=int, default=5)
    args = ap.parse_args(argv)
    import aida_kernel
    from wrap.backends.compare import FIELDS, OUT_OF_STEP, Comparison, _messages, focused_goal
    from wrap.backends.fellowship import FellowshipBackend, MACHINE_BLOCK_RE, state_from_payload
    from wrap.cli import resolve_fsp_path

    env = dict(os.environ, FSP_MACHINE="1")
    fellowship = FellowshipBackend(str(resolve_fsp_path()), env)
    kernel = aida_kernel.Kernel()
    session = kernel.session()

    def theirs(c):
        out = fellowship.request(c)
        blocks = MACHINE_BLOCK_RE.findall(out)
        return state_from_payload(blocks[-1].strip()) if blocks else {}

    def mine(c):
        return state_from_payload(session.request(c))

    def quiet_fields_differ(fs, ks):
        # messages as the comparison takes them (the kernel's D-04/D-17 warnings left out)
        return [(f, fs.get(f), ks.get(f)) for f in FIELDS
                if (_messages(fs, f, False) != _messages(ks, f, True) if f in ("errors", "warnings", "notes")
                    else fs.get(f) != ks.get(f))]

    lo, hi = (int(x) for x in args.seeds.split(":"))
    counts, events, compared, shown, complete = collections.Counter(), collections.Counter(), 0, 0, 0
    out = args.out.open("w") if args.out else None
    for seed in range(lo, hi):
        rng = random.Random(seed)
        logic, minimal, decls = environment(rng)
        side = rng.choice(["theorem", "antitheorem"])
        # the prologue goes to both and is not compared: the last seed may have left them apart
        prologue = ["machine quiet off.", "discard all.", "minimal." if minimal else "full.", f"{logic}."]
        for c in prologue:
            theirs(c)
            mine(c)
        script = [*decls, f"{side} t : ({prop(rng, 3)})."]
        steps = args.steps
        cmp = Comparison(send_kernel=mine, instances=aida_kernel.instances)
        verdict, at, diffs, quiet, goal_side = "same", None, [], False, None
        i = -1
        while i + 1 < len(script) or steps > 0:
            if i + 1 == len(script):
                script.append(command(rng, goal_side))   # written for the goal now in focus
                steps -= 1
            i += 1
            c = script[i]
            if fellowship.lost:
                verdict, at = "process-ended", i
                break
            try:
                fs = theirs(c)
            except Exception as e:                       # Fellowship ended its process (D-07)
                verdict, at, diffs = "process-ended", i, [("exception", repr(e), None)]
                fellowship = FellowshipBackend(str(resolve_fsp_path()), env)
                session = kernel.session()
                break
            ks = mine(c)
            if c.strip() in ("machine quiet on.", "machine quiet off."):
                quiet = c.strip() == "machine quiet on."
            if not fs or "mode" not in fs:
                continue                                 # a parse error without a payload
            compared += 1
            quiet_diffs = []
            if quiet:
                # a quiet reply shows no goals: its fields are compared as they are, and the full
                # state is compared through a probe that changes nothing (`machine` keeps the
                # proof and repeats the messages), then quiet mode is set again
                quiet_diffs = quiet_fields_differ(fs, ks)
                fs, ks = theirs("machine quiet off."), mine("machine quiet off.")
                theirs("machine quiet on.")
                mine("machine quiet on.")
            if "goals" in fs:
                goal_side = (focused_goal(fs) or {}).get("side")
            v, d = cmp.step(c, fs, ks)
            if quiet_diffs and v in ("same", "D-19"):
                v, d = "differ", quiet_diffs
            if v in ("D-19", "D-18"):
                events[f"{v} (continued)"] += 1
            if v in OUT_OF_STEP:
                verdict, at, diffs = v, i, d
                break
        if at is None:
            complete += 1
        counts[verdict] += 1
        if out:
            out.write(json.dumps({"seed": seed, "verdict": verdict, "at": at, "prologue": prologue, "script": script,
                                  "diffs": [(f, repr(a)[:500], repr(b)[:500]) for f, a, b in diffs]}) + "\n")
        if verdict == "differ" and shown < args.show:
            shown += 1
            print(f"--- seed {seed}: logic {logic}{' minimal' if minimal else ''}, at step {at}: {script[at]!r}")
            print("    " + "\n    ".join(script[:at + 1]))
            for f, a, b in diffs:
                print(f"    {f}:\n      fellowship {str(a)[:400]}\n      kernel     {str(b)[:400]}")
    fellowship.close()
    print(f"seeds {lo}:{hi}, {compared} states compared; {complete} of {hi - lo} seeds compared to their end; "
          f"seeds by how they ended: {dict(counts.most_common())}; continued past: {dict(events.most_common())}")
    return 0 if counts.get("differ", 0) == 0 else 1


if __name__ == "__main__":
    sys.exit(main())
