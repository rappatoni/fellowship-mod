"""M2: the kernel's substitution and sort inference against the wrapper and Fellowship.

    m2_checks.py KERNEL_BIN subst [--generated N] [--seed S] SOURCE...
    m2_checks.py KERNEL_BIN sorts SOURCE...
    m2_checks.py KERNEL_BIN probe [--generated N] [--seed S] [--fsp PATH]

SOURCE is a directory of traces or a ``toplevel.jsonl`` (as for
parse_diff.py).

subst
    (a) Generated propositions, names and terms: the kernel's substitution
    (SPEC A.3) gives what ``core/ac/prop.py`` gives, printed.  Where the
    name is also a propositional symbol of the proposition, prop.py leaves
    it, Fellowship stops with an assertion and the kernel refuses (D-07):
    counted apart, and the kernel must refuse.
    (b) Every recorded step ``elim [t].`` at a goal whose formula is a
    quantifier: the instance the kernel computes (amendment 7) is among the
    formulas of the goals Fellowship answers with.

sorts
    Every recorded declaration, denial, statement and cut is replayed
    through the kernel (``aida-kernel script``) after the environment it
    was given in (and, for a cut, the variables of the goal); the kernel
    accepts exactly what Fellowship accepted, and refuses with Fellowship's
    words what it refused with a sort, referent or name error.

probe
    Generated statements ``exists x:N, B`` (and ``exists x,v:N, B``), B with
    nested binders whose names occur in the witness t, run live through
    Fellowship (the pinned build): theorem, ``elim [t].``, discard.  The goal
    Fellowship answers with is the kernel's instance, byte for byte, the
    names of renamed binders included; over several names Fellowship
    captures (D-16) and the kernel follows amendment 7.

Exit status 0 when every comparison agrees.  AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import argparse
import json
import random
import re
import subprocess
import sys
from collections import Counter
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[2]))

from core.ac.prop import (
    BinOp,
    PApp,
    PBin,
    PFalse,
    PNeg,
    PQuant,
    Prop,
    PSym,
    PTrue,
    Quantifier,
    SArr,
    SSym,
    TApp,
    TSym,
    parse_term,
)

#: The refusals sort inference gives (SPEC Part D), as Fellowship words them.
SORT_ERROR = re.compile(
    r"^(Symbol .* undefined|(A symbol|Symbols) named .* already defined|Term .* is not a function|Function .* cannot be applied"
    r"|Proposition .* is not a (predicate|boolean)|Predicate .* cannot be applied|.* is a proposition, not a sort"
    r"|The (sort of the )?referent )")
LOCATION = re.compile(r"^Line \d+, character \d+: ")


def kernel(binary: str, args: list, lines: list) -> list:
    if not lines:
        return []
    out = subprocess.run([binary, *args], input="".join(line + "\n" for line in lines),
                         capture_output=True, text=True, check=True).stdout.splitlines()
    if len(out) != len(lines):
        raise SystemExit(f"{binary} {' '.join(args)}: {len(out)} answers for {len(lines)} lines")
    return out


def trace_files(sources):
    for source in sources:
        path = Path(source)
        yield from (sorted(path.rglob("*.jsonl")) if path.is_dir() else [path])


def records(sources):
    for f in trace_files(sources):
        with open(f) as handle:
            lines = [json.loads(line) for line in handle]
        if lines and "statement" in lines[0] and lines[0].get("format", "").startswith("aida-trace"):
            yield "attempt", lines
        else:
            for rec in lines:
                yield "toplevel", [rec]


def current_goal(state):
    goals = (state or {}).get("goals") or []
    if goals and goals[0] == "goal":
        goals = [goals]             # the recorder writes a list of one goal as the goal
    try:
        index = int((state or {}).get("current-goal-index", "1")) - 1
    except ValueError:
        index = 0
    return goals[index] if 0 <= index < len(goals) else (goals[0] if goals else None)


def goal_field(goal, key):
    for item in (goal or [])[1:]:
        if isinstance(item, list) and item and item[0] == key:
            return item[1:]
    return []


def goal_vars(goal):
    out = []
    for entry in goal_field(goal, "env"):
        fields = {k: v for k, v in entry if isinstance(entry, list)} if isinstance(entry, list) else {}
        if "name" in fields and "sort" in fields:
            out.append(f"{fields['name']}:{fields['sort']}")
    return out


def all_formulas(state):
    out = set()

    def walk(x):
        if isinstance(x, list):
            if len(x) == 2 and x[0] in ("active-prop", "prop") and isinstance(x[1], str):
                out.add(x[1])
            for y in x:
                walk(y)

    walk((state or {}).get("goals", []))
    return out


def errors(state):
    return [LOCATION.sub("", e) for e in (state or {}).get("errors", [])]


def refusals(state):
    """Fellowship's answers refusing a command: its errors, and its notes
    (a sort, referent or name error is given as a note)."""
    return errors(state) + [n for n in (state or {}).get("notes", []) if SORT_ERROR.match(n)]


# -- subst ----------------------------------------------------------------------------

NAMES = ["x", "y", "z", "y2"]


def g_term(r, depth):
    if depth <= 0 or r.random() < 0.5:
        return TSym(r.choice(NAMES + ["c"]))
    return TApp(TSym(r.choice(["f", "g"])), g_term(r, depth - 1))


def g_prop(r, depth):
    roll = r.random()
    if depth <= 0 or roll < 0.2:
        return r.choice([PTrue(), PFalse(), PSym("A"), PSym(r.choice(NAMES)),
                         PApp(PSym("P"), g_term(r, 2)), PApp(PApp(PSym("R"), g_term(r, 1)), g_term(r, 1))])
    if roll < 0.3:
        return PNeg(g_prop(r, depth - 1))
    if roll < 0.55:
        names = tuple(r.sample(NAMES, r.randint(1, 3)))
        sort = SSym("N") if r.random() < 0.7 else SArr(SSym("N"), SSym("N"))
        return PQuant(r.choice([Quantifier.FORALL, Quantifier.EXISTS]), names, sort, g_prop(r, depth - 1))
    return PBin(g_prop(r, depth - 1), r.choice([BinOp.IMP, BinOp.MINUS]), g_prop(r, depth - 1))


def bound_names(p) -> set:
    if isinstance(p, PNeg):
        return bound_names(p.body)
    if isinstance(p, PBin):
        return bound_names(p.left) | bound_names(p.right)
    if isinstance(p, PQuant):
        return set(p.names) | bound_names(p.body)
    return set()


def prop_symbols(p) -> set:
    if isinstance(p, PSym):
        return {p.name}
    if isinstance(p, PApp):
        return prop_symbols(p.pred)
    if isinstance(p, PNeg):
        return prop_symbols(p.body)
    if isinstance(p, PBin):
        return prop_symbols(p.left) | prop_symbols(p.right)
    if isinstance(p, PQuant):
        return prop_symbols(p.body)
    return set()


def capturing_instance(active: str, t: str):
    """Fellowship's instance of a quantifier over several names (D-16): the
    body's substitution, under the remaining names without renaming them."""
    p = Prop.parse(active)
    if not isinstance(p, PQuant) or len(p.names) < 2:
        return None
    return str(PQuant(p.quantifier, p.names[1:], p.sort, p.body.subst(p.names[0], parse_term(t))))


def check_subst(binary, sources, n, seed):
    failures, counts = [], Counter()
    r = random.Random(seed)
    cases = []
    for _ in range(n):
        p, name, t = g_prop(r, r.randint(1, 5)), r.choice(NAMES), g_term(r, 2)
        cases.append((p, name, t))
    answers = kernel(binary, ["subst"], [f"{p}\t{name}\t{t}" for p, name, t in cases])
    for (p, name, t), answer in zip(cases, answers):
        ok, _, text = answer.partition(" ")
        if prop_symbols(p) & ({name} | bound_names(p)):
            # D-07: Fellowship's assertion, at the name or at a binder it renames;
            # prop.py leaves the symbol
            if ok == "ERR" or str(p.subst(name, t)) == text:
                counts["subst (a): a propositional symbol of that name, the kernel refuses or it is not reached"] += 1
            else:
                failures.append(f"subst (a) {p} [{name}:={t}]: kernel {answer}, expected a refusal (D-07)")
            continue
        expected = str(p.subst(name, t))
        if ok == "OK" and text == expected:
            counts["subst (a): as prop.py"] += 1
        else:
            failures.append(f"subst (a) {p} [{name}:={t}]: kernel {answer}, prop.py {expected}")

    # (b) Fellowship's instances at elim [t]
    elim_arg = re.compile(r"^elim\s*\[(.*)\]\s*\.$")
    steps = []
    for kind, recs in records(sources):
        if kind != "attempt":
            continue
        prev = recs[0].get("opened")
        for rec in recs[1:]:
            if "command" not in rec:
                continue
            m = elim_arg.match(rec["command"].strip())
            goal = current_goal(prev)
            active = goal_field(goal, "active-prop")
            if m and active and active[0].startswith(("forall ", "exists ")) and not errors(rec.get("state")):
                steps.append((active[0], m.group(1), all_formulas(rec.get("state")), rec["command"]))
            prev = rec.get("state")
    answers = kernel(binary, ["inst"], [f"{a}\t{t}" for a, t, _, _ in steps])
    for (active, t, formulas, command), answer in zip(steps, answers):
        ok, _, text = answer.partition(" ")
        if ok == "OK" and text in formulas:
            counts["subst (b): Fellowship's instance at elim [t]"] += 1
        elif ok == "ERR" and "propositional variable" in text and not formulas:
            counts["subst (b): D-07, Fellowship's process ends, the kernel refuses"] += 1
        elif ok == "OK" and capturing_instance(active, t) in formulas:
            counts["subst (b): D-16, Fellowship captures, the kernel follows amendment 7"] += 1
        else:
            failures.append(f"subst (b) {command} at {active}: kernel {answer}; Fellowship's goals {sorted(formulas)}")
    return failures, counts


# -- probe ---------------------------------------------------------------------------

PROBE_NAMES = ["x", "y", "z", "y2", "z2"]
PROBE_ENV = ["declare N : type.", "declare x, y, z, y2, z2, c : N.", "declare f, g : N -> N.",
             "declare P : N -> bool.", "declare R : N -> N -> bool.", "declare A : bool."]


def p_term(r, depth):
    if depth <= 0 or r.random() < 0.45:
        return TSym(r.choice(PROBE_NAMES + ["c"]))
    return TApp(TSym(r.choice(["f", "g"])), p_term(r, depth - 1))


def p_prop(r, depth):
    """Well-sorted under PROBE_ENV; no propositional symbol named like a
    first-order name (D-07)."""
    roll = r.random()
    if depth <= 0 or roll < 0.2:
        return r.choice([PTrue(), PFalse(), PSym("A"), PApp(PSym("P"), p_term(r, 2)),
                         PApp(PApp(PSym("R"), p_term(r, 1)), p_term(r, 1))])
    if roll < 0.3:
        return PNeg(p_prop(r, depth - 1))
    if roll < 0.6:
        names = tuple(r.sample(PROBE_NAMES, r.randint(1, 2)))
        return PQuant(r.choice([Quantifier.FORALL, Quantifier.EXISTS]), names, SSym("N"), p_prop(r, depth - 1))
    return PBin(p_prop(r, depth - 1), r.choice([BinOp.IMP, BinOp.MINUS]), p_prop(r, depth - 1))


def check_probes(binary, n, seed, fsp):
    sys.path.insert(0, str(Path(__file__).resolve().parent))
    import reference

    from core.ac.prop import term_to_command
    from wrap.backends.fellowship import FellowshipBackend

    path, digest, is_ref = reference.resolve(fsp)
    print(reference.describe(path, digest, is_ref))
    env = reference.env_with(path)
    env["FSP_MACHINE"] = "1"
    backend = FellowshipBackend(str(path), env)
    failures, counts = [], Counter()
    r = random.Random(seed)
    probes = []
    try:
        def send(command):
            return backend.state_of(backend.request(command), command_for_error=command)

        for line in PROBE_ENV:
            send(line)
        for i in range(n):
            names = ("x",) if r.random() < 0.8 else ("x", r.choice(PROBE_NAMES[1:]))
            if r.random() < 0.5:
                # capture forced: a binder over v whose body mentions x, a witness with v
                v = r.choice(PROBE_NAMES[1:])
                vs = (v,) if r.random() < 0.6 else (v, r.choice([n for n in PROBE_NAMES[1:] if n != v]))
                inner = PBin(p_prop(r, 2), r.choice([BinOp.IMP, BinOp.MINUS]), PApp(PApp(PSym("R"), TSym("x")), TSym(v)))
                body = PQuant(r.choice([Quantifier.FORALL, Quantifier.EXISTS]), vs, SSym("N"), inner)
                if r.random() < 0.5:
                    body = PBin(p_prop(r, 1), BinOp.IMP, body)
                statement = PQuant(Quantifier.EXISTS, names, SSym("N"), body)
                t = r.choice([TSym(v), TApp(TSym("f"), TSym(v)), TApp(TSym("g"), TApp(TSym("f"), TSym(v)))])
            else:
                statement = PQuant(Quantifier.EXISTS, names, SSym("N"), p_prop(r, r.randint(1, 4)))
                t = p_term(r, 2)
            opened = send(f"theorem p{i} : ({statement.to_command()}).")
            active = goal_field(current_goal(opened), "active-prop")
            if refusals(opened) or not active:
                failures.append(f"probe: Fellowship refuses the statement {statement}: {refusals(opened)}")
                continue
            after = send(f"elim {term_to_command(t)}.")   # term_to_command brackets it
            answer = goal_field(current_goal(after), "active-prop")
            send("discard theorem.")
            probes.append((active[0], str(t), answer[0] if answer and not refusals(after) else None))
    finally:
        backend.close()
    answers = kernel(binary, ["inst"], [f"{a}\t{t}" for a, t, _ in probes])
    for (active, t, fellowship), answer in zip(probes, answers):
        ok, _, text = answer.partition(" ")
        if ok == "OK" and text == fellowship:
            counts["probe: Fellowship's instance, names included"] += 1
            if set(re.findall(r"\b[a-z]\w*\b", text)) - set(re.findall(r"\b[a-z]\w*\b", active + " " + t)):
                counts["probe: ... of which a binder renamed (a fresh name)"] += 1
        elif ok == "OK" and fellowship is not None and fellowship == capturing_instance(active, t):
            counts["probe: D-16, Fellowship captures, the kernel follows amendment 7"] += 1
        else:
            failures.append(f"probe elim [{t}] at {active}: kernel {answer}, Fellowship {fellowship}")
    return failures, counts


# -- sorts -------------------------------------------------------------------------

CHECKED = re.compile(r"^\s*(declare|deny|theorem|antitheorem|cut)\b")


def check_sorts(binary, sources):
    failures, counts = [], Counter()
    lines, expect = [], []          # expect[i]: None (not compared) or (answer wanted, context)

    def feed(line, wanted=None, context=""):
        lines.append(line)
        expect.append(None if wanted is None else (wanted, context))

    def wanted_of(state):
        errs = [e for e in refusals(state) if SORT_ERROR.match(e)]
        if errs:
            return "ERR " + errs[0]
        if refusals(state):
            return None                 # refused for another reason: not compared
        return "OK"

    for kind, recs in records(sources):
        head = recs[0]
        feed("#reset")
        for env_line in head.get("env", []):
            feed(env_line, "OK", "environment")
        if kind == "toplevel":
            command = head.get("command", "")
            if CHECKED.match(command) and not command.lstrip().startswith("cut"):
                feed(command, wanted_of(head.get("state")), command)
            continue
        feed(head["statement"], "OK", "statement")
        prev = head.get("opened")
        for rec in recs[1:]:
            command = rec.get("command", "")
            if command.lstrip().startswith("cut"):
                feed("#vars " + ",".join(goal_vars(current_goal(prev))))
                feed(command, wanted_of(rec.get("state")), f"{head['statement']} / {command}")
            if "state" in rec:
                prev = rec["state"]
    answers = kernel(binary, ["script"], lines)
    for line, answer, want in zip(lines, answers, expect):
        if want is None:
            continue
        wanted, context = want
        if answer == wanted:
            counts[f"sorts: {'accepted' if wanted == 'OK' else 'refused'} by both"] += 1
        elif line.lstrip().startswith("cut") and "already defined" in wanted and answer == "OK":
            # the cut's label against the goal's names: the proof-state engine's test (M4)
            counts["sorts: a cut's label already taken (the proof-state engine's test, M4)"] += 1
        elif answer == "SKIP":
            counts["sorts: not checked by the script mode"] += 1
        else:
            failures.append(f"sorts {line!r} ({context}): kernel {answer!r}, Fellowship {wanted!r}")
    return failures, counts


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("binary")
    ap.add_argument("check", choices=["subst", "sorts", "probe"])
    ap.add_argument("sources", nargs="*")
    ap.add_argument("--fsp", metavar="PATH", help="run this Fellowship binary instead of the pinned reference")
    ap.add_argument("--generated", type=int, default=20000)
    ap.add_argument("--seed", type=int, default=20261206)
    args = ap.parse_args(argv)
    if args.check == "subst":
        failures, counts = check_subst(args.binary, args.sources, args.generated, args.seed)
    elif args.check == "probe":
        failures, counts = check_probes(args.binary, args.generated, args.seed, args.fsp)
    else:
        failures, counts = check_sorts(args.binary, args.sources)
    for key in sorted(counts):
        print(f"  {counts[key]:7d}  {key}")
    for f in failures[:40]:
        print("FAIL", f)
    print(f"{len(failures)} failure(s)")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
