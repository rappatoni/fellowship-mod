"""Gate G4, reviewer's check (Claude Fable 5.2): the type check's two routes on terms that
are wrong.

The suite's shadow run compares 7,838 type checks of which 4 are refusals, so it shows that
the direct route accepts what the replay accepts and says little about the other direction.
Here every statement of the tracked scripts (lj scripts included) is unfolded as the
implementer's sweep does (kernel/tools/typecheck_sweep.py); each term both routes accept is
changed in one place (a variable, a binder's name or proposition, a site's proposition or
kind, a dropped binder, a subterm put in another's place, a first-order term or sort), and
the changed term goes through `_typecheck_replay` and `_typecheck_direct`.

    python route_mutants.py OUT.jsonl [--jobs 8] [--timeout 900] [--statements 12] [--mutants 30]

One JSON line per changed term: the kind of change, each route's verdict with its reason.
"""

from __future__ import annotations

import argparse
import concurrent.futures
import json
import random
import subprocess
import sys
import warnings
import zlib
from copy import deepcopy
from pathlib import Path

ROOT = Path.cwd()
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


def mutants(term, rng, limit, declared):
    """Up to `limit` single changes of `term`: (kind, changed term)."""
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
    while len(chosen) < limit and any(by_kind.values()):
        for kind in sorted(by_kind):
            if by_kind[kind] and len(chosen) < limit:
                chosen.append((kind, by_kind[kind].pop()))
    out = []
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
        out.append((kind, copy, None))
    return out


def one_script(script: str, statements: int, per: int) -> None:
    import logging
    logging.disable(logging.WARNING)
    from core.dc.typecheck import TypeCheckFailed, _reason, _typecheck_direct, _typecheck_replay, direct_certificate
    from core.dc.unfold import unfold
    from core.dc.debate_graph import referent_scope
    from core.ac import referents as referents_mod
    from wrap.cli import execute_script, setup_prover

    rng = random.Random(zlib.crc32(script.encode()))
    prover = setup_prover()

    def run(check, term, prop, anti, env):
        try:
            check(prover, term, "mut", prop, anti, referents=env)
            return "accepted", ""
        except TypeCheckFailed as e:
            return f"refused {_reason(e)}", str(e)[-300:] if "shapes first differ" in str(e) else str(e)[:300]
        except Exception as e:
            try:
                prover.send_command("discard theorem.")
            except Exception:
                pass
            return f"error {type(e).__name__}", str(e)[:300]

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
            head = {"script": script, "logic": logic, "statement": prop, "side": statement[1], "referents": env}
            r, rm = run(_typecheck_replay, term, prop, anti, env)
            d, dm = run(_typecheck_direct, term, prop, anti, env)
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
                    r, rm = run(_typecheck_replay, changed, prop, anti, env)
                    d, dm = run(_typecheck_direct, changed, prop, anti, env)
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


def main(argv=None) -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("out", type=Path, nargs="?")
    ap.add_argument("--jobs", type=int, default=8)
    ap.add_argument("--timeout", type=int, default=900)
    ap.add_argument("--statements", type=int, default=12)
    ap.add_argument("--mutants", type=int, default=30)
    ap.add_argument("--scripts", nargs="*")
    ap.add_argument("--one", help=argparse.SUPPRESS)
    args = ap.parse_args(argv)
    if args.one:
        one_script(args.one, args.statements, args.mutants)
        return 0
    scripts = args.scripts or sorted(p.relative_to(ROOT).as_posix() for p in ROOT.rglob("*.fspy")
                                     if ".venv" not in p.parts and "target" not in p.parts)

    def one(script):
        cmd = [sys.executable, __file__, "--one", script, "--statements", str(args.statements),
               "--mutants", str(args.mutants)]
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
    return 0


if __name__ == "__main__":
    sys.exit(main())
