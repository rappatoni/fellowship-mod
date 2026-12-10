"""Gate G4, reviewer's check (Claude Fable 5.2): the kernel's reader of the wrapper's grammar
against Lark on texts the suite does not contain.

The suite's shadow run compares 548,069 texts of which 33 are refused by both: it shows the
two readers agree on what the wrapper writes, and little about texts that are wrong or
unusual.  Three sources here, for each start symbol:

- `short`: every sequence of up to LENGTH tokens of a small alphabet;
- `grammar`: random derivations of the grammar, printed with random extra brackets and
  spacing, then changed in up to three tokens (dropped, doubled, swapped, replaced);
- `chars`: random strings of the characters the lexers treat specially.

    python parser_fuzz.py OUT.jsonl --source short|grammar|chars --seconds 600 --jobs 8

Compared as the shadow mode does (core/ac/syntax._parse_shadow): both read -> the same
shape (core/ac/kernel_tree.shape); one refuses -> a difference.
"""

from __future__ import annotations

import argparse
import itertools
import json
import multiprocessing
import random
import sys
import time
from pathlib import Path

sys.path.insert(0, str(Path.cwd()))

PROOF = ["x", "k", "f", "?x", "1", "*", "(", ")", "\\x:A.", "μk:A.<", "μ'x:A.<", "||", ">", ",", ":", ".", "?", "!",
         "N", "IN", "[", "]", "A"]
PROP = ["A", "P", "x", "?x", "->", "-", "~", "(", ")", "[", "]", "forall x:N,", "exists x,y:N,", "true", "false", ",", ":"]
SORT = ["N", "type", "bool", "->", "(", ")", "[", "]", "x"]
FO = ["f", "x", "?x", "(", ")", "[", "]", "!y", "1"]
ALPHABET = {"term": PROOF, "context": PROOF, "prop": PROP, "sort": SORT, "foterm": FO}
CHARS = list("x1?!.:;'|<>-~*()[],\\ _") + ["μ", "λ", "IN", "OUT", "UNDEC", "true", "forall ", "A", "N", "¬", "⊤", "∀", "\t", "\n"]


def compare(text, start):
    from core.ac import kernel_tree
    from core.ac.syntax import _parse_lark
    try:
        a, ae = _parse_lark(text, start), None
    except Exception as e:                           # noqa: BLE001
        a, ae = None, f"{type(e).__name__}"
    try:
        b, be = kernel_tree.parse(text, start), None
    except Exception as e:                           # noqa: BLE001
        b, be = None, f"{type(e).__name__}: {e}"[:160]
    if ae is None and be is None:
        try:
            sa, sb = kernel_tree.shape(a), kernel_tree.shape(b)
        except RecursionError:
            return "both read", None
        return "both read", None if sa == sb else {"lark": repr(sa)[:400], "kernel": repr(sb)[:400]}
    if ae is not None and be is not None:
        return "both refuse", None
    return "one refuses", {"lark": ae or "read", "kernel": be or "read"}


# -- random derivations ---------------------------------------------------------------------

def g_sort(r, d):
    if d <= 0 or r.random() < 0.5:
        return r.choice(["N", "M", "type", "bool"])
    return r.choice([f"{g_sort(r, d-1)} -> {g_sort(r, d-1)}", f"({g_sort(r, d-1)})", f"[{g_sort(r, d-1)}]",
                     f"({g_sort(r, d-1)}) -> {g_sort(r, d-1)}"])


def g_fo(r, d):
    if d <= 0 or r.random() < 0.45:
        return r.choice(["x", "y", "c", "f", "?x", "!y", "_T_"])
    return r.choice([f"{g_fo(r, d-1)} {g_fo(r, d-1)}", f"({g_fo(r, d-1)})", f"[{g_fo(r, d-1)}]",
                     f"f ({g_fo(r, d-1)}) {g_fo(r, d-1)}"])


def g_prop(r, d):
    if d <= 0 or r.random() < 0.3:
        return r.choice(["A", "B", "true", "false", "P x", "P [f x]", "R x ?y", "_F_", "⊤", "IN"])
    k = r.randrange(9)
    a, b = g_prop(r, d - 1), g_prop(r, d - 1)
    return [f"{a} -> {b}", f"{a} - {b}", f"~{a}", f"-{a}", f"({a})", f"forall x:{g_sort(r, 1)}, {a}",
            f"(exists x,y:N, {a}) -> {b}", f"({a}) {g_fo(r, 1)}", f"¬({a} - {b})"][k]


def g_site(r):
    n = r.choice(["1", "2", "1.2", "10.3.1", "IN", "OUT", "UNDEC"])
    a = r.choice(["", "", f":{g_prop(r, 1)}"])
    return n, a


def g_term(r, d):
    if d <= 0 or r.random() < 0.25:
        n, a = g_site(r)
        return r.choice(["x", "y", "ax", f"x:{g_prop(r, 1)}", f"?{n}{a}", f"!{n}{a}", "_T_"])
    k = r.randrange(8)
    if k == 0:
        return f"\\x:{g_prop(r, 1)}.{g_term(r, d-1)}"
    if k == 1:
        return f"μk:{g_prop(r, 1)}.<{g_term(r, d-1)}||{g_ctx(r, d-1)}>"
    if k == 2:
        return f"{g_ctx(r, d-1)}*{g_term(r, d-1)}"
    if k == 3:
        return f"({g_fo(r, 1)},{g_term(r, d-1)})"
    if k == 4:
        return f"({g_term(r, d-1)})"
    if k == 5:
        return f"\\x:{g_sort(r, 1)}.{g_term(r, d-1)}"
    if k == 6:
        return f"({g_ctx(r, d-1)})*{g_term(r, d-1)}"
    return f"\\y:{g_prop(r, 1)}.({g_ctx(r, d-1)}*{g_term(r, d-1)})"


def g_ctx(r, d):
    if d <= 0 or r.random() < 0.25:
        n, a = g_site(r)
        return r.choice(["k", "x", "den", f"k:{g_prop(r, 1)}", f"{n}{a}?", f"{n}{a}!", "_F_"])
    k = r.randrange(9)
    if k == 0:
        return f"\\k:{g_prop(r, 1)}.{g_ctx(r, d-1)}"
    if k == 1:
        return f"μ'x:{g_prop(r, 1)}.<{g_term(r, d-1)}||{g_ctx(r, d-1)}>"
    if k == 2:
        return f"{g_term(r, d-1)}*{g_ctx(r, d-1)}"
    if k == 3:
        return f"({r.choice(['x', 'w'])}:{g_sort(r, 1)}).{g_ctx(r, d-1)}"
    if k == 4:
        return f"({g_ctx(r, d-1)})"
    if k == 5:
        return f"{g_fo(r, 2)}*{g_ctx(r, d-1)}"
    if k == 6:
        return f"({g_term(r, d-1)})*{g_ctx(r, d-1)}"
    if k == 7:
        return f"?x*{g_ctx(r, d-1)}"
    return f"\\y:{g_prop(r, 1)}.(x:N).{g_ctx(r, d-1)}"


GEN = {"term": g_term, "context": g_ctx, "prop": g_prop, "sort": g_sort, "foterm": g_fo}
SPLIT = __import__("re").compile(r"\s+|(\|\||->|;:'|;:|μ'|[A-Za-z_][A-Za-z0-9_]*|[0-9]+|.)")


def tokens(text):
    return [t for t in SPLIT.findall(text) if t]


def changed(r, text):
    toks = tokens(text)
    for _ in range(r.randrange(4)):
        if not toks:
            break
        i = r.randrange(len(toks))
        k = r.randrange(4)
        if k == 0:
            del toks[i]
        elif k == 1:
            toks.insert(i, toks[i])
        elif k == 2 and len(toks) > 1:
            j = r.randrange(len(toks))
            toks[i], toks[j] = toks[j], toks[i]
        else:
            toks[i] = r.choice(PROOF + PROP)
    sep = r.choice([" ", " ", ""])
    out = ""
    for t in toks:
        # no separator only where two tokens would not run together
        if sep == "" and out and (out[-1].isalnum() or out[-1] == "_") and (t[0].isalnum() or t[0] == "_"):
            out += " "
        out += sep + t if out else t
    return out


def work(job):
    source, seed, seconds, length = job
    r = random.Random(seed if isinstance(seed, int) else 0)
    counts, found = {}, []
    end = time.time() + seconds

    def one(text, start):
        outcome, diff = compare(text, start)
        counts[f"{start}: {outcome}"] = counts.get(f"{start}: {outcome}", 0) + 1
        if diff is not None and len(found) < 400:
            found.append({"source": source, "start": start, "text": text, **diff})
            counts[f"{start}: DIFFERENCE"] = counts.get(f"{start}: DIFFERENCE", 0) + 1

    if source == "short":
        start, part, parts = seed                    # one start symbol, one residue class
        alphabet = ALPHABET[start]
        n = 0
        for size in range(0, length + 1):
            for seq in itertools.product(alphabet, repeat=size):
                n += 1
                if n % parts == part:
                    one(" ".join(seq), start)
        return counts, found
    while time.time() < end:
        start = r.choice(list(GEN))
        if source == "grammar":
            one(changed(r, GEN[start](r, r.randrange(1, 5))), start)
        else:
            one("".join(r.choice(CHARS) for _ in range(r.randrange(1, 10))), start)
    return counts, found


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("out", type=Path)
    ap.add_argument("--source", required=True)
    ap.add_argument("--seconds", type=int, default=600)
    ap.add_argument("--jobs", type=int, default=8)
    ap.add_argument("--length", type=int, default=4)
    ap.add_argument("--starts", default="term,context,prop,sort,foterm")
    args = ap.parse_args()
    if args.source == "short":
        jobs = [("short", (s, p, args.jobs), 0, args.length) for s in args.starts.split(",") for p in range(args.jobs)]
    else:
        jobs = [(args.source, 1000 + i, args.seconds, 0) for i in range(args.jobs)]
    total, found = {}, []
    with multiprocessing.Pool(args.jobs) as pool:
        for counts, f in pool.imap_unordered(work, jobs):
            for k, v in counts.items():
                total[k] = total.get(k, 0) + v
            found += f
    with args.out.open("w") as out:
        out.write(json.dumps({"source": args.source, "counts": total}) + "\n")
        for f in found:
            out.write(json.dumps(f, ensure_ascii=False) + "\n")
    for k in sorted(total):
        print(f"{k}: {total[k]}")
    print(f"{len(found)} difference(s) kept")


if __name__ == "__main__":
    main()
