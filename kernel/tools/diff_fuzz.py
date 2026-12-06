"""Differential check of generated propositional terms against the pinned Fellowship replay.

Each seed builds a random binary proposition, a signature, a proof or a refutation,
and the steps for exactly that term. Every second seed mutates one leaf or binder.
Fellowship supplies the verdict; no kernel result is used to construct the expectation.
A disagreement retains both inputs and the seed. Run again with --start SEED --count 1.
"""

import argparse
import collections
import concurrent.futures
import hashlib
import itertools
from pathlib import Path
import random
import subprocess
import tempfile

import reference
from replay_cert import payloads
from trace_to_cert import code_of


def proposition(rng, depth, atoms):
    if not depth or rng.randrange(5) == 0:
        return rng.choice(atoms)
    return (
        rng.choice(("->", "-")),
        proposition(rng, depth - 1, atoms),
        proposition(rng, depth - 1, atoms),
    )


def printed(p):
    if isinstance(p, str):
        return p
    op, a, b = p
    return f"({printed(a)}{op}{printed(b)})"


def specimen(seed):
    rng = random.Random(seed)
    mode = rng.choice(("lk", "lj"))
    minimal = rng.choice((False, True))
    names = [f"P{i}_{rng.randrange(10000)}" for i in range(rng.randint(2, 5))]
    symbols = names + ["true", "false"]
    axioms = {p: f"a{i}" for i, p in enumerate(symbols)}
    denials = {p: f"d{i}" for i, p in enumerate(symbols)}
    env = [f"declare {', '.join(names)} : bool."]
    env += [f"declare {name} : ({p})." for p, name in axioms.items()]
    env += [f"deny {name} : ({p})." for p, name in denials.items()]
    slots = []
    counter = itertools.count()
    commands = []

    # Slots shared by a command and its term make the mutation the same on both routes.
    def slot(name, choices):
        key = f"@{len(slots)}@"
        slots.append((key, name, choices))
        return key

    def build(p, proof, hyps, ccls, budget):
        if budget and rng.randrange(8) == 0:
            cut = rng.choice(symbols)
            name = f"k{next(counter)}"
            commands.append(f"cut ({cut}) {name}.")
            h = hyps if proof else [(p, name)] + hyps
            d = [(p, name)] + ccls if proof else ccls
            t = build(cut, True, h, d if mode == "lk" else [], budget - 1)
            e = build(cut, False, h, d, budget - 1)
            mu = ";:" if proof else ";:'"
            return f"{mu}{name}:{printed(p)}.<{t}:{cut}:{e}>"
        visible = hyps if proof else ccls
        matches = [n for formula, n in visible if formula == p]
        if matches and rng.randrange(2):
            name = rng.choice(matches)
        elif isinstance(p, str):
            if (
                proof and p == "true" or not proof and p == "false" and not minimal
            ) and rng.randrange(2):
                commands.append("elim.")
                return "_T_" if proof else "_F_"
            name = (axioms if proof else denials)[p]
        else:
            op, a, b = p
            if (op == "->") == proof:
                n = slot(f"x{next(counter)}", [rng.choice(names)])
                commands.append(f"elim {n}.")
                h = [(a, n)] + hyps if proof else hyps
                d = ccls if proof else [(b, n)] + (ccls if mode == "lk" else [])
                child = build(b if proof else a, proof, h, d, max(0, budget - 1))
                return f"\\{n}:{printed(a if proof else b)}.({child})"
            commands.append("elim.")
            if proof:
                left = build(b, False, hyps, ccls, max(0, budget - 1))
                right = build(a, True, hyps, ccls, max(0, budget - 1))
            else:
                left = build(
                    a, True, hyps, ccls if mode == "lk" else [], max(0, budget - 1)
                )
                right = build(b, False, hyps, ccls, max(0, budget - 1))
            return f"({left})*({right})"
        alternatives = ["missing", "_"]
        if isinstance(p, str):
            others = [q for q in symbols if q != p]
            alternatives.append((axioms if proof else denials)[rng.choice(others)])
        key = slot(name, alternatives)
        commands.append(f"{'axiom' if proof else 'moxia'} {key}.")
        return key

    p = proposition(rng, rng.randint(1, 4), symbols)
    proof = rng.choice((True, False))
    body = build(p, proof, [], [], 3)
    # Resolve leaf placeholders before their enclosing binder placeholders.
    mutated = rng.randrange(len(slots)) if seed % 2 and slots else None
    for i in reversed(range(len(slots))):
        key, name, alternatives = slots[i]
        value = rng.choice(alternatives) if i == mutated else name
        body = body.replace(key, value)
        commands = [s.replace(key, value) for s in commands]
    prop = printed(p)
    side = "proof" if proof else "refutation"
    statement = f"{'theorem' if proof else 'antitheorem'} sample : ({prop})."
    logic = "minimal" if minimal else "full"
    script = (
        "\n".join([mode + ".", logic + ".", *env, statement, *commands, "qed."]) + "\n"
    )
    cert = (
        "\n".join(
            [
                "aida-certificate 1",
                f"id fuzz-{seed}",
                f"logic {mode} {logic}",
                *env,
                f"statement {statement}",
                f"side {side}",
                f"term {body}",
            ]
        )
        + "\n"
    )
    return script, cert


def boundary_specimen(seed):
    """Repeat the phase boundaries in randomly named signatures, in all four logics."""
    rng = random.Random(seed)
    mode = rng.choice(("lk", "lj"))
    minimal = rng.choice(("minimal", "full"))
    n, m, r = (f"{prefix}{rng.randrange(100000)}" for prefix in ("N", "M", "R"))
    env = [f"declare {n}, {m} : type."]
    family = seed % 4
    divergence = None
    if family == 0:
        # Amendment 7, D-15: the reference admits the affine first-order binder.
        statement = f"theorem sample : (forall x:{n}, true)."
        term = f"\\_:{n}._T_"
        steps = ["elim _.", "elim."]
        divergence = ("D-15", "Affine_first_order_binder")
    elif family == 1:
        # D-16: the reference's captured annotation is refused before its later leaf.
        env += [
            f"declare {r} : {n} -> {n} -> bool.",
            f"declare ax : (forall z:{n}, {r}[z][z]).",
        ]
        statement = f"theorem sample : (forall a,x:{n}, {r}[a][x])."
        term = f"\\x:{n}.\\y:{n}.;:k:{r} y y.<ax:forall z:{n},{r} z z:y*k>"
        steps = [
            "elim x.",
            "elim y.",
            f"cut (forall z:{n}, {r}[z][z]) k.",
            "axiom ax.",
            "elim [y].",
            "axiom k.",
        ]
        divergence = ("D-16", "AnnotationMismatch")
    elif family == 2:
        env += [f"declare c : {m}."]
        statement = f"theorem sample : (exists z:{n}, true)."
        term = "(c,_T_)"
        steps = ["elim [c].", "elim."]
    else:
        statement = "antitheorem sample : (false)."
        term = "_F_"
        steps = ["elim."]
    side = "refutation" if family == 3 else "proof"
    script = (
        "\n".join([mode + ".", minimal + ".", *env, statement, *steps, "qed."]) + "\n"
    )
    cert = (
        "\n".join(
            [
                "aida-certificate 1",
                f"id edge-{seed}",
                f"logic {mode} {minimal}",
                *env,
                f"statement {statement}",
                f"side {side}",
                f"term {term}",
            ]
        )
        + "\n"
    )
    return script, cert, divergence


def compare(seed, fsp, kernel, failures, boundary=False):
    divergence = None
    if boundary:
        script, cert, divergence = boundary_specimen(seed)
    else:
        script, cert = specimen(seed)
    states = payloads(script, fsp)
    errors = [msg for state in states for msg in state.get("errors", [])]
    if errors:
        expect = "refused " + code_of(errors[0])
    elif states and any(
        "sample defined." in msg for msg in states[-1].get("notes", [])
    ):
        expect = "accepted strict"
    else:
        raise RuntimeError(
            f"seed {seed}: incomplete Fellowship replay; final state {states[-1:]}"
        )
    if divergence:
        if expect != "accepted strict":
            raise RuntimeError(f"boundary seed {seed}: reference unexpectedly {expect}")
        expected_kernel = "refused " + divergence[1]
        cert += f"verdict {expected_kernel}\ndivergence {divergence[0]} fellowship {expect}\n"
        expect = divergence[0] + " " + expected_kernel
    else:
        cert += f"verdict {expect}\n"
    with tempfile.TemporaryDirectory() as work:
        path = Path(work) / "input.cert"
        path.write_text(cert)
        result = subprocess.run(
            [kernel, "check", path], capture_output=True, text=True, timeout=60
        )
    if result.returncode:
        failures.mkdir(parents=True, exist_ok=True)
        case = f"edge-{seed}" if boundary else str(seed)
        (failures / f"{case}.fsp").write_text(script)
        (failures / f"{case}.cert").write_text(cert)
        return "mismatch", f"seed {seed}: {result.stderr.strip()}"
    return expect, None


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("kernel", type=Path)
    parser.add_argument("--count", type=int, default=20000)
    parser.add_argument(
        "--boundary",
        action="store_true",
        help="exercise D-15, D-16, witness sorts and minimal logic",
    )
    parser.add_argument("--start", type=int, default=0)
    parser.add_argument("--jobs", type=int, default=4)
    parser.add_argument("--failures", type=Path, required=True)
    args = parser.parse_args()
    fsp, digest, pinned = reference.resolve()
    kernel = args.kernel.resolve()
    print(reference.describe(fsp, digest, pinned), flush=True)
    print(
        f"kernel {kernel} SHA-256 {hashlib.sha256(kernel.read_bytes()).hexdigest()}",
        flush=True,
    )
    counts = collections.Counter()
    if args.jobs < 1 or args.count < 1:
        parser.error("--jobs and --count must be positive")
    with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
        for i in range(args.start, args.start + args.count, 128):
            seeds = range(i, min(i + 128, args.start + args.count))
            for verdict, error in pool.map(
                lambda s: compare(s, fsp, kernel, args.failures, args.boundary), seeds
            ):
                counts[verdict] += 1
                if error:
                    print(error, flush=True)
                    print(dict(counts), flush=True)
                    return 1
            if (i - args.start) % 1024 == 0:
                print(f"{sum(counts.values())} completed", flush=True)
    print(dict(sorted(counts.items())), flush=True)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
