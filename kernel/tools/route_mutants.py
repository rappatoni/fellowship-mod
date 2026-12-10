"""The type check's two routes on wrong terms (kernel/PLAN.md item 30; G4 condition 6).

The suite contains almost no wrong term, so a shadow run of it cannot notice a kernel that
accepts too much.  Here every statement of the tracked scripts is unfolded as
kernel/tools/typecheck_sweep.py does (with the referent environment); each term both routes
accept is changed in one place (a variable, a binder's name or proposition, a site's
proposition or kind, a dropped binder, a subterm put in another's place, a first-order term,
sort or variable), and the changed term goes through ``_typecheck_replay`` and
``_typecheck_direct``.  In scripts in ``lj`` and in minimal logic, where an unfolded debate
seldom type-checks, the arguments' own proof terms are changed too.  The column ``sites`` is
an independent comparison of the kernel's sites with the term's for every term the direct
route accepts.

    .venv/bin/python kernel/tools/route_mutants.py OUT.jsonl [--jobs 8] [--timeout 900]
        [--statements 12] [--arguments 40] [--mutants 30] [--scripts S ...]

One JSON line per term; at the end a summary (also written to OUT.summary.txt): per logic and
source, how the two routes answered; every changed term the replay refuses and the kernel
accepts, with why; the pairs of codes of the terms both refuse.

Written by the G4 reviewer (Claude Fable 5.2, kernel/reviews/G4-review-checks/route_mutants.py)
and taken over by the implementer (Claude Opus 5.5) as condition 6 asks: the arguments' own
terms in lj and minimal logic, the summary, paths from the script's location.
"""

from __future__ import annotations

import argparse
import concurrent.futures
import json
import random
import re
import subprocess
import sys
import warnings
import zlib
from copy import deepcopy
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))


def slots(n):
    """The proof-term children of a node: (attribute, child)."""
    from core.ac.ast import ProofTerm, Hyp, Pyh
    out = []
    for attr in ("term", "context"):
        c = getattr(n, attr, None)
        if isinstance(c, ProofTerm) and not isinstance(c, (Hyp, Pyh)):
            out.append((attr, c))
    return out


def nodes_of(root):
    """Every node with its parent and slot (None for the root), without recursion."""
    out, stack = [], [(root, None, None)]
    while stack:
        n, parent, attr = stack.pop()
        out.append((n, parent, attr))
        for a, c in slots(n):
            stack.append((c, n, a))
    return out


def term_sites(term):
    """The sites of a term in printing order: (kind, side, proposition or None)."""
    from core.ac.ast import Mu, Mutilde, Cons, Sonc, Goal, Laog, Deleg, Geled
    out, stack = [], [term]
    while stack:
        n = stack.pop()
        if isinstance(n, (Goal, Laog, Deleg, Geled)):
            out.append(("obligation" if isinstance(n, (Goal, Laog)) else "delegation",
                        "right" if isinstance(n, (Goal, Deleg)) else "left", n.prop))
            continue
        if isinstance(n, Sonc):
            kids = [n.context, n.term]
        elif isinstance(n, (Mu, Mutilde, Cons)):
            kids = [n.term, n.context]
        else:
            kids = [c for _, c in slots(n)]
        stack.extend(reversed(kids))
    return out


def sites_agree(prover, term, prop, anti, env):
    """What a comparison of the kernel's sites with the term's own would say (the check the
    direct route does not make): `agree`, or where they first differ."""
    import aida_kernel
    from core.dc.typecheck import direct_certificate
    from core.dc.debate_graph import canonical_prop
    try:
        verdict, lines = aida_kernel.check_direct(direct_certificate(prover, term, "mut", prop, anti, env))
    except Exception as e:
        return f"no answer: {type(e).__name__}"
    mine = term_sites(term)
    if len(mine) != len(lines):
        return f"{len(mine)} site(s) in the term, {len(lines)} reported"
    for k, ((kind, side, p), line) in enumerate(zip(mine, lines), 1):
        head, _, reported = line.rpartition(" ; ")
        words = head.split(" : ")[0].split()
        if words[-2:] != [kind, side]:
            return f"site {k}: the term has a {kind} {side}, the kernel reports {' '.join(words[-2:])}"
        if p is None:
            return f"site {k}: no proposition in the term"
        try:
            if canonical_prop(str(p)) != canonical_prop(reported):
                return f"site {k}: the term has {p}, the kernel reports {reported}"
        except Exception as e:
            return f"site {k}: not compared ({type(e).__name__})"
    return "agree"


def mutants(term, rng, limit, declared, rounds=1):
    """Up to `limit` single changes of `term`: (kind, changed term).  With `rounds` > 1 the
    candidates are taken again, each time with new random replacements; a changed term
    already made is dropped."""
    from core.ac.ast import (Mu, Mutilde, Lamda, Admal, Goal, Laog, Deleg, Geled, ID, DI, Term, Context,
                             LamdaFO, ConsFO, TermsPairFO, DestructTermsPairFO)
    base = nodes_of(term)
    if len(base) > 4000:
        return []
    index = list(range(len(base)))
    props, names, fos, sorts = [], [], [], []
    for n, _, _ in base:
        for p in (getattr(n, "prop", None), getattr(getattr(n, "di", None), "prop", None) if isinstance(n, Lamda) else None,
                  getattr(getattr(n, "id", None), "prop", None) if isinstance(n, Admal) else None):
            if isinstance(p, str) and p not in props:
                props.append(p)
        if isinstance(n, (Mu,)):
            names.append(n.id.name)
        if isinstance(n, Mutilde):
            names.append(n.di.name)
        if isinstance(n, Lamda):
            names.append(n.di.di.name)
        if isinstance(n, Admal):
            names.append(n.id.id.name)
        if isinstance(n, (LamdaFO, DestructTermsPairFO)):
            names.append(n.var)
            sorts.append(n.sort)
        if isinstance(n, ConsFO):
            fos.append(n.fo_term)
        if isinstance(n, TermsPairFO):
            fos.append(n.witness)
    names = sorted(set(names)) + sorted(declared)[:40] + ["zz_new"]
    props = props + ["zz_P", "false", "true"]
    candidates = []
    for i in index:
        n, parent, attr = base[i]
        if isinstance(n, (DI, ID)):
            candidates.append(("leaf-name", i))
            if n.prop is not None:
                candidates.append(("leaf-prop", i))
        if isinstance(n, (Mu, Mutilde, Lamda, Admal)):
            candidates += [("binder-prop", i), ("binder-name", i)]
        if isinstance(n, (Goal, Laog, Deleg, Geled)):
            candidates.append(("site-kind", i))
            if n.prop is not None:
                candidates += [("site-prop", i), ("site-prop-none", i)]
        if isinstance(n, (Lamda, Admal, LamdaFO, DestructTermsPairFO)) and parent is not None:
            candidates.append(("drop-binder", i))
        if isinstance(n, Mu) and isinstance(n.context, ID) and n.context.name == n.id.name and parent is not None:
            candidates.append(("mu-unwrap", i))
        if parent is not None and len(base) > 3:
            candidates.append(("swap-subterm", i))
        if isinstance(n, (ConsFO, TermsPairFO)):
            candidates.append(("fo-term", i))
        if isinstance(n, (LamdaFO, DestructTermsPairFO)):
            candidates += [("fo-sort", i), ("fo-var", i)]
    rng.shuffle(candidates)
    # a spread over the kinds: at most `limit`, taking the kinds in turn
    by_kind = {}
    for kind, i in candidates:
        by_kind.setdefault(kind, []).append(i)
    chosen = []
    pools = {k: list(v) for k, v in by_kind.items()}
    for _round in range(rounds):
        by_kind = {k: list(v) for k, v in pools.items()}
        while len(chosen) < limit and any(by_kind.values()):
            for kind in sorted(by_kind):
                if by_kind[kind] and len(chosen) < limit:
                    chosen.append((kind, by_kind[kind].pop()))
        if len(chosen) >= limit:
            break
    out, seen = [], set()
    for kind, i in chosen:
        copy = deepcopy(term)
        nodes = nodes_of(copy)                      # same order as `base`
        n, parent, attr = nodes[i]
        other = lambda pool, cur: rng.choice([x for x in pool if str(x) != str(cur)] or [None])  # noqa: E731
        try:
            if kind == "leaf-name":
                new = other(names, n.name)
                if new is None:
                    continue
                n.name = new
            elif kind == "leaf-prop":
                n.prop = other(props, n.prop)
            elif kind == "binder-prop":
                new = other(props, None)
                if isinstance(n, (Mu, Mutilde)):
                    new = other(props, n.prop); n.prop = new
                elif isinstance(n, Lamda):
                    new = other(props, n.di.prop); n.di.prop = new
                else:
                    new = other(props, n.id.prop); n.id.prop = new
                if new is None:
                    continue
            elif kind == "binder-name":
                holder = n.id if isinstance(n, Mu) else n.di if isinstance(n, Mutilde) else n.di.di if isinstance(n, Lamda) else n.id.id
                new = other(names, holder.name)
                if new is None:
                    continue
                holder.name = new
            elif kind == "site-kind":
                swap = {Goal: Deleg, Deleg: Goal, Laog: Geled, Geled: Laog}[type(n)]
                new = swap(n.number, n.prop)
                if parent is None:
                    copy = new
                else:
                    setattr(parent, attr, new)
            elif kind == "site-prop":
                n.prop = other(props, n.prop)
            elif kind == "site-prop-none":
                n.prop = None
            elif kind in ("drop-binder",):
                inner = n.term if hasattr(n, "term") and isinstance(n, (Lamda, LamdaFO)) else n.context
                setattr(parent, attr, inner)
            elif kind == "mu-unwrap":
                setattr(parent, attr, n.term)
            elif kind == "swap-subterm":
                want = Term if isinstance(n, Term) else Context
                pool = [m for m, _, _ in nodes if isinstance(m, want) and m is not n]
                if not pool:
                    continue
                setattr(parent, attr, deepcopy(rng.choice(pool)))
            elif kind == "fo-term":
                cur = n.fo_term if isinstance(n, ConsFO) else n.witness
                new = other(fos, cur)
                if new is None:
                    continue
                if isinstance(n, ConsFO):
                    n.fo_term = deepcopy(new)
                else:
                    n.witness = deepcopy(new)
            elif kind == "fo-sort":
                new = other(sorts, n.sort)
                if new is None:
                    continue
                n.sort = deepcopy(new)
            elif kind == "fo-var":
                new = other(names, n.var)
                if new is None:
                    continue
                n.var = new
        except Exception as e:                       # a change the classes refuse to build
            out.append((kind, None, f"{type(e).__name__}: {e}"))
            continue
        try:
            from pres.gen import pres_str
            key = pres_str(deepcopy(copy))
        except Exception:
            key = None
        if key is not None:
            if key in seen:
                continue
            seen.add(key)
        out.append((kind, copy, None))
    return out


def run_route(prover, check, term, prop, anti, env):
    from core.dc.typecheck import TypeCheckFailed, _reason

    try:
        check(prover, term, "mut", prop, anti, referents=env)
        return "accepted", ""
    except TypeCheckFailed as e:
        if check is _replay() and prover.lost:
            return "unavailable", str(e)[:300]
        return f"refused {_reason(e)}", str(e)[-300:] if "shapes first differ" in str(e) else str(e)[:300]
    except Exception as e:
        try:
            prover.send_command("discard theorem.")
        except Exception:
            pass
        return f"error {type(e).__name__}", str(e)[:300]


def one_script(script: str, statements: int, per: int, arguments: int = 0, per_lj_minimal: int = 0,
               lk_in_lj: bool = False) -> None:
    import logging
    logging.disable(logging.WARNING)
    from core.dc.typecheck import _typecheck_direct, _typecheck_replay, direct_certificate
    from core.dc.unfold import unfold
    from core.dc.debate_graph import referent_scope, witness_key
    from core.ac import referents as referents_mod
    from wrap.cli import execute_script, setup_prover

    rng = random.Random(zlib.crc32(script.encode()))
    prover = setup_prover()
    logic = ""

    try:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            execute_script(prover, str(ROOT / script), strict=False, stop_on_error=False, isolate=False,
                           render_files=False, stop_marker=False)
        try:
            prover.send_command("discard theorem.")
        except Exception:
            pass
        doc = prover.graph
        logic = f"{prover.doc.logic}{' minimal' if prover.doc.minimal else ''}"
        declared = list(prover.declarations)
        todo = list(doc.statements())
        rng.shuffle(todo)
        done = 0
        for statement in todo:
            if done >= statements:
                break
            if statement[0].startswith(witness_key("")):
                continue                     # a referent's witness: a node, not a statement
            prop, anti = doc.nodes[statement[0]], statement[1] == "context"
            try:
                term = unfold(doc, statement)
                scope = dict(referent_scope(term))
                for n, srt in doc.contexts.get(statement[0]) or ():
                    if referents_mod.is_referent(n) and srt:
                        scope.setdefault(n, srt)
                env = ", ".join(f"{n}:{srt}" for n, srt in sorted(scope.items())) or None
            except Exception as e:
                print(json.dumps({"script": script, "statement": prop, "unfold": f"{type(e).__name__}: {e}"[:200]}), flush=True)
                continue
            head = {"script": script, "logic": logic, "source": "statement", "statement": prop,
                    "side": statement[1], "referents": env}
            r, rm = run_route(prover, _typecheck_replay, term, prop, anti, env)
            d, dm = run_route(prover, _typecheck_direct, term, prop, anti, env)
            base = dict(head, kind="unchanged", replay=r, direct=d, replay_message=rm, direct_message=dm)
            if d == "accepted":
                base["sites"] = sites_agree(prover, term, prop, anti, env)
            print(json.dumps(base), flush=True)
            if r != "accepted" or d != "accepted":
                continue
            done += 1
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                made = mutants(term, rng, per, declared)
            for kind, changed, failed in made:
                if changed is None:
                    print(json.dumps(dict(head, kind=kind, built=failed)), flush=True)
                    continue
                with warnings.catch_warnings():
                    warnings.simplefilter("ignore")
                    r, rm = run_route(prover, _typecheck_replay, changed, prop, anti, env)
                    d, dm = run_route(prover, _typecheck_direct, changed, prop, anti, env)
                row = dict(head, kind=kind, replay=r, direct=d)
                if d == "accepted":
                    with warnings.catch_warnings():
                        warnings.simplefilter("ignore")
                        row["sites"] = sites_agree(prover, changed, prop, anti, env)
                if r.split()[0] != d.split()[0] or "error" in (r.split()[0], d.split()[0]):
                    row.update(replay_message=rm[-300:], direct_message=dm)
                    try:
                        with warnings.catch_warnings():
                            warnings.simplefilter("ignore")
                            row["certificate"] = direct_certificate(prover, changed, "mut", prop, anti, env)
                    except Exception as e:
                        row["certificate"] = f"<none: {type(e).__name__}: {e}>"[:300]
                print(json.dumps(row), flush=True)
    finally:
        prover.close()
    if logic.startswith("lj") or logic.endswith("minimal"):
        theorems_as_arguments(script, logic, rng, arguments, per_lj_minimal)
    elif logic == "lk" and lk_in_lj:
        # the script run in lj: its arguments that still type-check there are lj terms (the lj
        # scripts alone have too few for 1,000 changed terms)
        theorems_as_arguments(script, "lj", rng, arguments, per, in_lj=True)


#: ``theorem``/``antitheorem`` blocks become arguments, so the wrapper records their terms
_AS_ARGUMENT = [(re.compile(r"^(\s*)theorem(\s)"), r"\1argument\2"),
                (re.compile(r"^(\s*)lemma(\s)"), r"\1argument\2"),
                (re.compile(r"^(\s*)antitheorem(\s)"), r"\1counterargument\2"),
                (re.compile(r"^(\s*)qed\.\s*$"), r"\1dixi.")]


def theorems_as_arguments(script, logic, rng, arguments, per, in_lj=False):
    """The script's own arguments, and its theorems run as arguments (the same steps), each
    term changed up to `per` times (G4 condition 6: at least 1,000 changed terms in lj and in
    minimal logic, where unfolded debates seldom type-check)."""
    import tempfile
    from wrap.cli import execute_script, setup_prover
    text = []
    for line in (ROOT / script).read_text().splitlines():
        for pattern, replacement in _AS_ARGUMENT:
            line = pattern.sub(replacement, line)
        if in_lj:
            line = re.sub(r"^(\s*)lk\.(\s*)$", r"\1lj.\2", line)
        text.append(line)
    if in_lj and not any(re.match(r"^\s*lj\.\s*$", ln) for ln in text):
        text.insert(0, "lj.")
    prover = setup_prover()

    with tempfile.TemporaryDirectory() as tmp:
        copy = Path(tmp) / Path(script).name
        copy.write_text("\n".join(text) + "\n")
        try:
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                execute_script(prover, str(copy), strict=False, stop_on_error=False, isolate=False,
                               render_files=False, stop_marker=False)
            try:
                prover.send_command("discard theorem.")
            except Exception:
                pass
            if in_lj and prover.doc.logic != "lj":
                return
            source = "argument (lk script run in lj)" if in_lj else "argument"
            mutate_arguments(prover, script, logic, list(prover.declarations), rng, arguments, per,
                             rounds=1 if in_lj else 200, source=source)
        finally:
            prover.close()


def mutate_arguments(prover, script, logic, declared, rng, limit, per, rounds=1, source="argument"):
    """The arguments' own proof terms, each against its conclusion on its side (G4 condition 6:
    in lj and minimal logic the unfolded debates seldom type-check)."""
    from core.dc.typecheck import direct_certificate
    done = 0
    for name, argument in list(prover.arguments.items()):
        if done >= limit:
            break
        body = getattr(argument, "body", None)
        if body is None or getattr(argument, "composed", False):
            continue
        from core.dc.cite import cited_names
        if cited_names(body):
            # a citation is another argument, which the certificate does not declare (the
            # wrapper type-checks only unfolded terms, where citations are expanded)
            print(json.dumps({"script": script, "logic": logic, "source": source, "argument": name,
                              "skipped": "cites " + ", ".join(sorted(cited_names(body)))}), flush=True)
            continue
        prop, anti = argument.conclusion, bool(argument.is_anti)
        head = {"script": script, "logic": logic, "source": source, "argument": name,
                "statement": prop, "side": "context" if anti else "term", "referents": None}
        r, rm = run_route(prover, _replay(), body, prop, anti, None)
        d, dm = run_route(prover, _direct(), body, prop, anti, None)
        base = dict(head, kind="unchanged", replay=r, direct=d, replay_message=rm, direct_message=dm)
        if d == "accepted":
            base["sites"] = sites_agree(prover, body, prop, anti, None)
        print(json.dumps(base), flush=True)
        if r != "accepted" or d != "accepted":
            continue
        done += 1
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            made = mutants(body, rng, per, declared, rounds)
        for kind, changed, failed in made:
            if changed is None:
                print(json.dumps(dict(head, kind=kind, built=failed)), flush=True)
                continue
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                r, rm = run_route(prover, _replay(), changed, prop, anti, None)
                d, dm = run_route(prover, _direct(), changed, prop, anti, None)
            row = dict(head, kind=kind, replay=r, direct=d)
            if d == "accepted":
                with warnings.catch_warnings():
                    warnings.simplefilter("ignore")
                    row["sites"] = sites_agree(prover, changed, prop, anti, None)
            if r.split()[0] != d.split()[0] or "error" in (r.split()[0], d.split()[0]):
                row.update(replay_message=rm[-300:], direct_message=dm)
                try:
                    row["certificate"] = direct_certificate(prover, changed, "mut", prop, anti, None)
                except Exception as e:
                    row["certificate"] = f"<none: {type(e).__name__}: {e}>"[:300]
            print(json.dumps(row), flush=True)


def _replay():
    from core.dc.typecheck import _typecheck_replay
    return _typecheck_replay


def _direct():
    from core.dc.typecheck import _typecheck_direct
    return _typecheck_direct


def summary(rows) -> str:
    """The table a packet reports (plan item 30)."""
    import collections
    out = []
    terms = [r for r in rows if "replay" in r]
    # The G5 and G6 raw rows predate the separate transport outcome.
    def has_reference(row):
        message = row.get("replay_message", "")
        return row["replay"].split()[0] in ("accepted", "refused") and not (
            "Prover I/O EOF:" in message or "the prover session is lost:" in message)

    base = [r for r in terms if r.get("kind") == "unchanged"]
    mut = [r for r in terms if r.get("kind") != "unchanged"]
    missing_base = sum(not has_reference(r) for r in base)
    missing_mut = sum(not has_reference(r) for r in mut)
    one_only = sum(has_reference(r) and {r["replay"].split()[0], r["direct"].split()[0]} == {"accepted", "refused"}
                   for r in base)
    notes = [r for r in rows if "note" in r]

    def cls(r):
        return f"{r['replay'].split()[0]} / {r['direct'].split()[0]}"
    out.append(f"{len({r['script'] for r in rows})} scripts; {len(base)} unchanged terms "
               f"({sum(r['replay'] == 'accepted' == r['direct'] for r in base)} accepted by both, "
               f"{one_only} by one only, {missing_base} without a reference verdict); "
               f"{len(mut)} changed terms ({missing_mut} without a reference verdict)")
    mut = [r for r in mut if has_reference(r)]
    out.append("")
    out.append("| logic | source | changed terms | both accept | both refuse | replay refuses, kernel accepts | replay accepts, kernel refuses |")
    out.append("|---|---|---|---|---|---|---|")
    groups = collections.defaultdict(collections.Counter)
    for r in mut:
        groups[(r.get("logic", "?"), r.get("source", "statement"))][cls(r)] += 1
    for (logic, source), c in sorted(groups.items()):
        out.append(f"| {logic} | {source} | {sum(c.values())} | {c['accepted / accepted']} | {c['refused / refused']} | "
                   f"{c['refused / accepted']} | {c['accepted / refused']} |")
    other = collections.Counter(cls(r) for r in mut if cls(r) not in
                                ("accepted / accepted", "refused / refused", "refused / accepted", "accepted / refused"))
    if other:
        out.append(f"errors: {dict(other)}")
    out.append("")
    wrong = [r for r in mut if cls(r) == "refused / accepted"]
    out.append(f"replay refuses, kernel accepts: {len(wrong)}")
    why = collections.Counter((r["replay"], r.get("sites", "?")) for r in wrong)
    for (reason, sites), n in why.most_common():
        out.append(f"  {n:6d}  replay {reason}; sites: {sites}")
    for r in wrong[:20]:
        out.append(f"    {r['script']} :: {r.get('argument') or r['statement']} :: {r['kind']}")
    out.append("")
    out.append("replay accepts, kernel refuses, by the kernel's code:")
    for k, n in collections.Counter(r["direct"] for r in mut if cls(r) == "accepted / refused").most_common():
        out.append(f"  {n:6d}  {k}")
    out.append("")
    both = collections.Counter((r["replay"], r["direct"]) for r in mut if cls(r) == "refused / refused")
    out.append(f"both refuse ({sum(both.values())}), by the pair of codes (Fellowship's, the kernel's):")
    for (a, b), n in both.most_common():
        out.append(f"  {n:6d}  {a.split(' ', 1)[-1]} / {b.split(' ', 1)[-1]}")
    out.append("")
    out.append(f"notes ({len(notes)}): " + "; ".join(n["script"] + ": " + n["note"][:60] for n in notes[:20]))
    return "\n".join(out) + "\n"


def main(argv=None) -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("out", type=Path, nargs="?")
    ap.add_argument("--jobs", type=int, default=8)
    ap.add_argument("--timeout", type=int, default=900)
    ap.add_argument("--statements", type=int, default=12)
    ap.add_argument("--mutants", type=int, default=30)
    ap.add_argument("--arguments", type=int, default=40)
    ap.add_argument("--lk-in-lj", action="store_true", help="also run every lk script in lj and change "
                    "the arguments that still type-check there")
    ap.add_argument("--mutants-lj-minimal", type=int, default=2000,
                    help="changes per argument term in lj and minimal logic")
    ap.add_argument("--summary-only", action="store_true", help="only print the summary of OUT")
    ap.add_argument("--scripts", nargs="*")
    ap.add_argument("--one", help=argparse.SUPPRESS)
    args = ap.parse_args(argv)
    if args.one:
        one_script(args.one, args.statements, args.mutants, args.arguments, args.mutants_lj_minimal, args.lk_in_lj)
        return 0
    if args.summary_only:
        text = summary([json.loads(ln) for ln in args.out.read_text().splitlines() if ln.startswith("{")])
        print(text, end="")
        return 0
    scripts = args.scripts or subprocess.run(["git", "ls-files", "*.fspy"], cwd=ROOT, capture_output=True,
                                             text=True).stdout.split()

    def one(script):
        cmd = [sys.executable, __file__, "--one", script, "--statements", str(args.statements),
               "--mutants", str(args.mutants), "--arguments", str(args.arguments),
               "--mutants-lj-minimal", str(args.mutants_lj_minimal)] + (["--lk-in-lj"] if args.lk_in_lj else [])
        try:
            done = subprocess.run(cmd, capture_output=True, text=True, timeout=args.timeout, cwd=ROOT)
            out, note = done.stdout, None if done.returncode == 0 else f"exit {done.returncode}: {(done.stderr or '')[-300:]}"
        except subprocess.TimeoutExpired as e:
            out = e.stdout.decode() if isinstance(e.stdout, bytes) else (e.stdout or "")
            note = f"timeout {args.timeout} s"
        rows = [ln for ln in out.splitlines() if ln.startswith("{")]
        if note:
            rows.append(json.dumps({"script": script, "note": note}))
        return rows

    with args.out.open("w") as log, concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
        for rows in pool.map(one, scripts):
            for row in rows:
                log.write(row + "\n")
            log.flush()
    text = summary([json.loads(ln) for ln in args.out.read_text().splitlines() if ln.startswith("{")])
    args.out.with_suffix(".summary.txt").write_text(text)
    print(text, end="")
    return 0


if __name__ == "__main__":
    sys.exit(main())
