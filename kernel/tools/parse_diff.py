"""M2: the kernel's reader against the wrapper's grammar and Fellowship's printing.

    parse_diff.py KERNEL_BIN [--generated N] [--seed S] SOURCE...

SOURCE is a directory of traces (``*.jsonl``, kernel/corpus/traces or
kernel/corpus-full/...) or a ``toplevel.jsonl``.  Three checks (PLAN 8, M2):

1. Trees.  Every printed proposition and proof term in the traces (goals'
   formulas, hypotheses, proof terms), and N generated ones, is parsed by the
   wrapper's Lark grammar (core/ac/syntax.py) and by the kernel; where both
   read it, the trees must be the same (the S-expressions of
   crates/aida-elab/src/dump.rs).  Lark's sublanguage is smaller: it has no
   ``/\\`` or ``\\/`` and no quantifier as an operand, so texts with those are
   counted, not compared; any other text Lark reads and the kernel does not
   is a failure.
2. Printing.  Every printed text from Fellowship is printed back by the
   kernel byte for byte (``print(parse(text)) == text``).
3. Commands.  Every command of the traces (environment, statement, steps,
   top-level commands) is read by the kernel's command parser exactly when
   Fellowship's parser read it (Fellowship's answer has no "Parse error").

Exit status 0 when all three hold.  AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import argparse
import json
import multiprocessing
import os
import random
import subprocess
import sys
from collections import Counter
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[2]))

import re

from core.ac import ast as A
from core.ac.prop import (
    BinOp,
    PApp,
    PBin,
    PCoNeg,
    PFalse,
    PNeg,
    PQuant,
    Prop,
    PSym,
    PTrue,
    Quantifier,
    SArr,
    SProp,
    SSet,
    SSym,
    TApp,
    TSym,
)
from core.ac.syntax import _parser, parse, parse_proof_term

#: Fellowship's terms for conjunction and disjunction, outside the kernel's
#: language (SPEC A.1, decision 9): L(t), R(t), and the pairs (t,t'),
#: (e,e'), (x:A,y:B).c, told from a first-order pair (u,t) by their first part.
_LEFT_RIGHT = re.compile(r"(?<![A-Za-z0-9_])[LR]\(")


def _proof_pair(text: str) -> bool:
    for start, ch in enumerate(text):
        if ch != "(":
            continue
        depth = 0
        for i in range(start + 1, len(text)):
            c = text[i]
            if c in "(<":
                depth += 1
            elif c in ")>":
                if depth == 0:
                    break
                depth -= 1
            elif c == "," and depth == 0:
                first = text[start + 1:i]
                if re.search(r"[?!]\d|\d[?!]|\\|;:|\*|:|_[TF]_", first):
                    return True
                break
    return False


class _Outside:
    def search(self, text: str) -> bool:
        return bool(_LEFT_RIGHT.search(text)) or (("/\\" in text or "\\/" in text) and _proof_pair(text))


OUTSIDE_KERNEL = _Outside()


class NotCommon(Exception):
    """A tree outside the sublanguage both parsers share."""


# -- the wrapper's trees as S-expressions (dump.rs) ---------------------------

def d_sort(s) -> str:
    if isinstance(s, SSet):
        return "(set)"
    if isinstance(s, SProp):
        return "(bool)"
    if isinstance(s, SSym):
        return f"(ssym {s.name})"
    if isinstance(s, SArr):
        return f"(arr {d_sort(s.left)} {d_sort(s.right)})"
    raise NotCommon(type(s).__name__)


def d_term(t) -> str:
    if isinstance(t, TSym):
        return f"(tsym {t.name})"
    if isinstance(t, TApp):
        return f"(tapp {d_term(t.fun)} {d_term(t.arg)})"
    raise NotCommon(type(t).__name__)


def d_prop(p) -> str:
    if isinstance(p, PTrue):
        return "(true)"
    if isinstance(p, PFalse):
        return "(false)"
    if isinstance(p, PSym):
        return f"(sym {p.name})"
    if isinstance(p, PApp):
        return f"(app {d_prop(p.pred)} {d_term(p.arg)})"
    if isinstance(p, PNeg):
        return f"(neg {d_prop(p.body)})"
    if isinstance(p, PCoNeg):
        return f"(minus (true) {d_prop(p.body)})"
    if isinstance(p, PBin):
        tag = {BinOp.IMP: "imp", BinOp.MINUS: "minus"}[p.op]
        return f"({tag} {d_prop(p.left)} {d_prop(p.right)})"
    if isinstance(p, PQuant):
        tag = {Quantifier.FORALL: "forall", Quantifier.EXISTS: "exists"}[p.quantifier]
        return f"({tag} ({' '.join(p.names)}) {d_sort(p.sort)} {d_prop(p.body)})"
    raise NotCommon(type(p).__name__)


def d_annot(text: str) -> str:
    return d_prop(Prop.parse(text))


def d_pt(n) -> str:
    def leaf(node, tag, label):
        if getattr(node, "prop", None) is not None:
            raise NotCommon("an annotated leaf or site")
        return f"({tag} {label})"

    if isinstance(n, A.Mu):
        return f"(mu {n.id.name} {d_annot(n.prop)} (cmd {d_pt(n.term)} - {d_pt(n.context)}))"
    if isinstance(n, A.Mutilde):
        return f"(mutilde {n.di.name} {d_annot(n.prop)} (cmd {d_pt(n.term)} - {d_pt(n.context)}))"
    if isinstance(n, A.Lamda):
        return f"(lam {n.di.di.name} {d_annot(n.di.prop)} {d_pt(n.term)})"
    if isinstance(n, A.LamdaFO):
        return f"(lam {n.var} {d_sort(n.sort)} {d_pt(n.term)})"
    if isinstance(n, A.Admal):
        return f"(colam {n.id.id.name} {d_annot(n.id.prop)} {d_pt(n.context)})"
    if isinstance(n, A.Sonc):
        return f"(sonc {d_pt(n.context)} {d_pt(n.term)})"
    if isinstance(n, A.Cons):
        return f"(cons {d_pt(n.term)} {d_pt(n.context)})"
    if isinstance(n, A.ConsFO):
        return f"(consfo {d_term(n.fo_term)} {d_pt(n.context)})"
    if isinstance(n, A.TermsPairFO):
        return f"(pair {d_term(n.witness)} {d_pt(n.term)})"
    if isinstance(n, A.DestructTermsPairFO):
        return f"(destruct {n.var} {d_sort(n.sort)} {d_pt(n.context)})"
    if isinstance(n, A.Goal):
        return leaf(n, "goal", n.number)
    if isinstance(n, A.Deleg):
        return leaf(n, "deleg", n.number)
    if isinstance(n, A.Laog):
        return leaf(n, "laog", n.number)
    if isinstance(n, A.Geled):
        return leaf(n, "geled", n.number)
    if isinstance(n, A.DI):
        return leaf(n, "di", n.name)
    if isinstance(n, A.ID):
        return leaf(n, "id", n.name)
    raise NotCommon(type(n).__name__)


def ambiguous(category: str, text: str) -> bool:
    """Whether Lark finds several readings: Fellowship's printing is not
    injective for a co-abstraction ending in a destructor on the left of
    `*` (SPEC C.3)."""
    start = "prop" if category == "prop" else (
        "context" if text.lstrip().startswith((";:'", "μ'")) else "term")
    tree = _parser("explicit").parse(text, start=start)
    return any(t.data == "_ambig" for t in tree.iter_subtrees())


def lark_tree(category: str, text: str) -> str:
    if category == "prop":
        return d_prop(parse(text, "prop"))
    return d_pt(parse_proof_term(text))


# -- the kernel's answers -----------------------------------------------------

def kernel(binary: str, args: list, lines: list) -> list:
    if not lines:
        return []
    out = subprocess.run([binary, *args], input="".join(line + "\n" for line in lines),
                         capture_output=True, text=True, check=True).stdout.splitlines()
    if len(out) != len(lines):
        raise SystemExit(f"{binary} {' '.join(args)}: {len(out)} answers for {len(lines)} lines")
    return out


# -- texts from the traces ----------------------------------------------------

def state_texts(state, props: set, terms: set) -> None:
    if not isinstance(state, dict):
        return
    if state.get("proof-term"):
        terms.add(state["proof-term"])

    def walk(x):
        if isinstance(x, list):
            if len(x) == 2 and x[0] in ("active-prop", "prop") and isinstance(x[1], str):
                props.add(x[1])
            for y in x:
                walk(y)

    walk(state.get("goals", []))


def parse_refused(state) -> bool:
    return any("Parse error" in e for e in (state or {}).get("errors", []))


def collect(sources: list):
    props, terms = set(), set()
    commands = {}                     # command -> Fellowship read it
    files = []
    for source in sources:
        path = Path(source)
        files += sorted(path.rglob("*.jsonl")) if path.is_dir() else [path]
    for f in files:
        with open(f) as handle:
            for line in handle:
                rec = json.loads(line)
                for env_line in rec.get("env", []):
                    commands.setdefault(env_line, True)
                if rec.get("statement"):
                    commands.setdefault(rec["statement"], True)
                if rec.get("command"):
                    state = rec.get("state")
                    commands[rec["command"]] = commands.get(rec["command"], True) and not parse_refused(state)
                for key in ("opened", "state", "final"):
                    state_texts(rec.get(key), props, terms)
    return props, terms, commands, len(files)


# -- generated texts (Fellowship's printing, core.ml:221-267, 601-668) ---------

def gen_sort(r, depth):
    if depth <= 0 or r.random() < 0.6:
        return r.choice(["N", "M"])
    left = gen_sort(r, depth - 1)
    return f"({left})->{gen_sort(r, depth - 1)}" if "->" in left else f"{left}->{gen_sort(r, depth - 1)}"


def gen_foterm(r, depth, atom=False):
    if depth <= 0 or r.random() < 0.5:
        return r.choice(["x", "y", "c", "?r"])
    arg = gen_foterm(r, depth - 1)
    text = f"{r.choice(['f', 'g'])} {'(' + arg + ')' if ' ' in arg else arg}"
    return f"({text})" if atom else text


PRIO = {"-": (4, True, False), "->": (6, False, True)}


def gen_prop(r, depth, parent=0, assoc=False):
    roll = r.random()
    if depth <= 0 or roll < 0.25:
        return r.choice(["A", "B", "true", "false", "P x", "P " + gen_foterm(r, 1, atom=True), "R x y"])
    if roll < 0.35:
        return "~" + gen_prop(r, depth - 1, 12)
    if roll < 0.5:
        q = r.choice(["forall", "exists"])
        names = ",".join(r.sample(["x", "y", "z"], r.randint(1, 2)))
        body = f"{q} {names}:{gen_sort(r, 1)},{gen_prop(r, depth - 1, 0)}"
        return f"({body})" if parent > 0 else body
    op = r.choice(["-", "->"])
    prio, left_assoc, right_assoc = PRIO[op]
    text = gen_prop(r, depth - 1, prio, left_assoc) + op + gen_prop(r, depth - 1, prio, right_assoc)
    return f"({text})" if prio < parent or (prio == parent and not assoc) else text


class Gen:
    def __init__(self, r):
        self.r = r
        self.site = 0

    def nsite(self):
        self.site += 1
        return ".".join(str(self.r.randint(1, 3)) for _ in range(self.r.randint(1, 3)))

    def term(self, d):
        r = self.r
        roll = r.random()
        if d <= 0 or roll < 0.2:
            return r.choice([f"?{self.nsite()}", f"!{self.nsite()}", "h", "_T_"]), "leaf"
        if roll < 0.35:
            body, kind = self.term(d - 1)
            return f"\\{r.choice(['x', 'h'])}:{gen_prop(r, 1)}." + (f"({body})" if kind == "sonc" else body), "lam"
        if roll < 0.45:
            body, kind = self.term(d - 1)
            return f"\\x:{gen_sort(r, 1)}." + (f"({body})" if kind == "sonc" else body), "lam"
        if roll < 0.55:
            return f"({gen_foterm(r, 1)},{self.term(d - 1)[0]})", "pair"
        if roll < 0.75:
            ctx, kind = self.ctx(d - 1)
            left = f"({ctx})" if kind in ("cons", "consfo", "destruct") else ctx
            return f"{left}*{self.term(d - 1)[0]}", "sonc"
        return f";:k:{gen_prop(r, 1)}.<{self.term(d - 1)[0]}||{self.ctx(d - 1)[0]}>", "mu"

    def ctx(self, d):
        r = self.r
        roll = r.random()
        if d <= 0 or roll < 0.2:
            return r.choice([f"{self.nsite()}?", f"{self.nsite()}!", "a", "_F_"]), "leaf"
        if roll < 0.35:
            body, kind = self.ctx(d - 1)
            return f"\\y:{gen_prop(r, 1)}." + (f"({body})" if kind in ("cons", "consfo") else body), "colam"
        if roll < 0.45:
            return f"(x:{gen_sort(r, 1)}).{self.ctx(d - 1)[0]}", "destruct"
        if roll < 0.55:
            fo = r.choice(["f c", "g (f x)", "?r", "f ?r"])
            return f"{fo}*{self.ctx(d - 1)[0]}", "consfo"
        if roll < 0.75:
            t, kind = self.term(d - 1)
            return (f"({t})" if kind == "sonc" else t) + f"*{self.ctx(d - 1)[0]}", "cons"
        return f";:'k:{gen_prop(r, 1)}.<{self.term(d - 1)[0]}||{self.ctx(d - 1)[0]}>", "mutilde"


def generated(n: int, seed: int):
    r = random.Random(seed)
    g = Gen(r)
    props = {gen_prop(r, r.randint(1, 5)) for _ in range(n)}
    terms = set()
    for _ in range(n):
        if r.random() < 0.5:
            terms.add(f";:thesis:{gen_prop(r, 2)}.<{g.term(r.randint(1, 5))[0]}||{g.ctx(r.randint(1, 5))[0]}>")
        else:
            terms.add(f";:'thesis:{gen_prop(r, 2)}.<{g.term(r.randint(1, 5))[0]}||{g.ctx(r.randint(1, 5))[0]}>")
    return props, terms


# -- the checks -----------------------------------------------------------------

def outside_lark(category: str, text: str) -> str | None:
    if "/\\" in text or "\\/" in text:
        return "conjunction or disjunction"
    if re.search(r"\\\w+:(bool|type)\.", text):
        return "a binder annotated with bool or type, which Lark reads as a proposition"
    return None


def lark_result(job):
    category, text = job
    try:
        return "tree", lark_tree(category, text)
    except NotCommon as e:
        return "not common", str(e)
    except Exception:
        return "refused", ""


def compare_trees(binary, category, texts, label, failures, counts, pool, max_length):
    texts = sorted(texts)
    answers = kernel(binary, ["parse", category], texts)
    jobs = [(category, t) for t in texts if len(t) <= max_length]
    results = dict(zip((t for _, t in jobs), pool.map(lark_result, jobs, chunksize=64)))
    for text, answer in zip(texts, answers):
        ok, _, rust = answer.partition(" ")
        if text not in results:
            counts[f"{label} {category}: longer than {max_length} characters, not given to Lark"] += 1
            continue
        status, lark = results[text]
        if status == "not common":
            counts[f"{label} {category}: outside the common sublanguage ({lark})"] += 1
            continue
        if status == "refused":
            reason = outside_lark(category, text)
            if ok == "OK" and reason:
                counts[f"{label} {category}: Lark cannot read ({reason})"] += 1
            elif ok == "OK":
                counts[f"{label} {category}: Lark cannot read, the kernel can (other)"] += 1
                if counts[f"{label} {category}: Lark cannot read, the kernel can (other)"] <= 5:
                    print(f"  note: Lark refuses, the kernel reads: {text[:200]}")
            elif OUTSIDE_KERNEL.search(text):
                counts[f"{label} {category}: outside both languages (L(..), R(..), proof pairs)"] += 1
            else:
                counts[f"{label} {category}: neither reads"] += 1
                print(f"  note: neither reads: {text[:200]}")
            continue
        if ok != "OK" or rust != lark:
            if ambiguous(category, text):
                counts[f"{label} {category}: several readings (Fellowship's printing, SPEC C.3)"] += 1
                continue
        if ok != "OK":
            failures.append(f"{label} {category}: Lark reads, the kernel refuses ({rust}): {text}")
        elif rust != lark:
            failures.append(f"{label} {category}: different trees for {text}\n  kernel {rust}\n  lark   {lark}")
        else:
            counts[f"{label} {category}: same tree"] += 1


def compare_printing(binary, category, texts, failures, counts):
    texts = sorted(texts)
    answers = kernel(binary, ["print", category], texts)
    for text, answer in zip(texts, answers):
        ok, _, printed = answer.partition(" ")
        if ok != "OK" and OUTSIDE_KERNEL.search(text):
            counts[f"printing {category}: outside the kernel's language (L(..), R(..), proof pairs)"] += 1
        elif ok != "OK":
            failures.append(f"printing {category}: the kernel refuses Fellowship's text ({printed}): {text}")
        elif printed != text:
            failures.append(f"printing {category}: not byte-identical\n  fellowship {text}\n  kernel     {printed}")
        else:
            counts[f"printing {category}: byte-identical"] += 1


def compare_commands(binary, commands, failures, counts):
    texts = sorted(commands)
    answers = kernel(binary, ["parse", "command"], texts)
    for text, answer in zip(texts, answers):
        read = answer.startswith("OK")
        if read == commands[text]:
            counts[f"commands: {'read' if read else 'refused'} by both"] += 1
        else:
            who = "the kernel reads, Fellowship refuses" if read else "Fellowship reads, the kernel refuses"
            failures.append(f"command: {who}: {text} ({answer})")


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("binary")
    ap.add_argument("sources", nargs="+")
    ap.add_argument("--generated", type=int, default=5000)
    ap.add_argument("--seed", type=int, default=20261206)
    ap.add_argument("--jobs", type=int, default=os.cpu_count())
    ap.add_argument("--lark-max-length", type=int, default=20000,
                    help="longer texts get the printing check only (Lark's Earley parser is slow)")
    args = ap.parse_args(argv)
    props, terms, commands, nfiles = collect(args.sources)
    print(f"{nfiles} trace file(s): {len(props)} proposition(s), {len(terms)} proof term(s), "
          f"{len(commands)} command(s)")
    failures, counts = [], Counter()
    pool = multiprocessing.Pool(args.jobs)
    m = args.lark_max_length
    compare_trees(args.binary, "prop", props, "traces", failures, counts, pool, m)
    compare_trees(args.binary, "proof", terms, "traces", failures, counts, pool, m)
    compare_printing(args.binary, "prop", props, failures, counts)
    compare_printing(args.binary, "proof", terms, failures, counts)
    compare_commands(args.binary, commands, failures, counts)
    gprops, gterms = generated(args.generated, args.seed)
    compare_trees(args.binary, "prop", gprops, "generated", failures, counts, pool, m)
    compare_trees(args.binary, "proof", gterms, "generated", failures, counts, pool, m)
    pool.close()
    compare_printing(args.binary, "prop", gprops, failures, counts)
    compare_printing(args.binary, "proof", gterms, failures, counts)
    for key in sorted(counts):
        print(f"  {counts[key]:7d}  {key}")
    for f in failures[:40]:
        print("FAIL", f)
    print(f"{len(failures)} failure(s)")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
