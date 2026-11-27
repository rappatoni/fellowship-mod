"""Tableau Machine difference tests: the case format, the three generators
(the course's model generator, GLIF's tableau, an AIDA document), the elpi
runner and the comparison of readings.

The Tableau Machine is Kohlhase and Schäfer's model of discourse
interpretation (LBS lecture notes, https://kwarc.info/teaching/LBS/notes.pdf).
Two implementations are run as they are, by path, never copied:

- the course's ``fol.elpi`` (FAU SymNLProj), directory ``AIDA_TM_COURSE``;
- GLIF's ``tableau.elpi`` (gl.kwarc.info/COMMA/glif-demo-ijcar-2020),
  directory ``AIDA_TM_GLIF``.

``AIDA_TM_ELPI`` is the elpi binary for the course (4.1.1 works),
``AIDA_TM_ELPI_OLD`` the one for GLIF and for the course with an overlay
(1.20; 4.1.1 rejects GLIF's code and cannot type-check an overlay placed
before ``fol.elpi``).
The overlays ``course_tm.elpi`` and ``glif_tm.elpi`` (next to this file) add
what both lack and AIDA shares with the notes: the chapter 5 pronoun rule
(a pronoun denotes an individual already present, never a new witness) and
sorted quantifiers.  Decided by the author 2026-11-26 (tasks.org,
aida-tm-difference-tests).

Formulas are s-expressions:

- ``(p P t...)``, ``(not A)``, ``(and A B)``, ``(or A B)``, ``(imp A B)``;
- ``(all x A)``, ``(ex x A)``: unsorted (the cases of 2026-11-25);
- ``(all x S A)``, ``(ex x S A)``: sorted;
- ``(pron ID x S A)``: a pronoun ``ID`` of sort ``S`` ("he walks":
  ``(pron he x iota (p walks x))``);
- ``(ind ID x S A)``: an indefinite ``ID`` of sort ``S`` ("a man walks");
- ``(eq s t)`` and the term ``(the x A)``: equality and descriptions (course
  only; AIDA has neither).

A case's ``decls`` maps each name to its sort; for sorted cases every
individual's sort is asserted as a unary fact before the sentences, so that
the two implementations see the same models.  A pronoun or indefinite
records the individual it takes as the fact ``ref_ID x``; the readings of
``ID`` are the individuals ``x`` of those facts across all models, a fresh
witness written ``new``.
"""

from __future__ import annotations

import itertools
import os
import re
import subprocess
import threading
from dataclasses import dataclass, field
from pathlib import Path

HERE = Path(__file__).resolve().parent
MAX_LINES = 5000


# ---------------------------------------------------------------- configuration

def config() -> dict | None:
    """The external paths, or None if any is missing (the tests skip)."""
    cfg = {
        "course": os.environ.get("AIDA_TM_COURSE"),
        "glif": os.environ.get("AIDA_TM_GLIF"),
        "elpi": os.environ.get("AIDA_TM_ELPI"),
        "elpi_old": os.environ.get("AIDA_TM_ELPI_OLD"),
    }
    if not all(cfg.values()):
        return None
    if not (Path(cfg["course"]) / "fol.elpi").is_file():
        return None
    if not (Path(cfg["glif"]) / "tableau.elpi").is_file():
        return None
    if not (os.access(cfg["elpi"], os.X_OK) and os.access(cfg["elpi_old"], os.X_OK)):
        return None
    return cfg


# ---------------------------------------------------------------- cases

@dataclass
class Case:
    id: str
    source: str
    sentences: list
    decls: dict = field(default_factory=dict)     # name -> sort (sorted cases)
    strict: set = field(default_factory=set)      # indices of sentences that are strict in AIDA
    expect: list | None = None                    # readings a source states (sets of literals)
    ask: str | None = None
    who: tuple | None = None
    note: str = ""
    aida: bool = False                            # generate an AIDA document and compare readings
    slow: bool = False

    @property
    def sorted(self) -> bool:
        return bool(self.decls)


def parse(s):
    toks = re.findall(r"\(|\)|[^\s()]+", s)
    pos = 0

    def rec():
        nonlocal pos
        t = toks[pos]
        pos += 1
        if t != "(":
            return t
        out = []
        while toks[pos] != ")":
            out.append(rec())
        pos += 1
        return out
    return rec()


class Unsupported(Exception):
    pass


def quant(f):
    """(var, sort or None, body) of a quantifier node."""
    if len(f) == 4:
        return f[1], f[2], f[3]
    return f[1], None, f[2]


def collect(f, bound, preds, consts, refs):
    op = f[0]
    if op == "p":
        preds.setdefault(f[1], set()).add(len(f) - 2)
        for t in f[2:]:
            collect_t(t, bound, preds, consts, refs)
    elif op == "not":
        collect(f[1], bound, preds, consts, refs)
    elif op in ("and", "or", "imp"):
        collect(f[1], bound, preds, consts, refs)
        collect(f[2], bound, preds, consts, refs)
    elif op in ("all", "ex"):
        v, _s, body = quant(f)
        collect(body, bound | {v}, preds, consts, refs)
    elif op in ("pron", "ind"):
        refs.append(f[1])
        collect(f[4], bound | {f[2]}, preds, consts, refs)
    elif op == "eq":
        collect_t(f[1], bound, preds, consts, refs)
        collect_t(f[2], bound, preds, consts, refs)
    else:
        raise ValueError(f)


def collect_t(t, bound, preds, consts, refs):
    if isinstance(t, list):
        assert t[0] == "the"
        collect(t[2], bound | {t[1]}, preds, consts, refs)
    elif t not in bound:
        consts.add(t)


def signature(c: Case):
    preds, consts, refs = {}, set(), []
    forms = [parse(s) for s in c.sentences]
    extra = []
    if c.ask:
        extra.append(parse(c.ask))
    if c.who:
        extra.append(parse(c.who[1]))
    for f in forms + extra:
        collect(f, frozenset([c.who[0]] if c.who else []), preds, consts, refs)
    consts |= set(c.decls)
    return forms, preds, consts, refs


def sorts_of(c: Case) -> list:
    out = set(c.decls.values())

    def walk(f):
        if not isinstance(f, list):
            return
        if f[0] in ("all", "ex") and len(f) == 4:
            out.add(f[2])
        if f[0] in ("pron", "ind"):
            out.add(f[3])
        for g in f[1:]:
            walk(g)
    for s in c.sentences:
        walk(parse(s))
    return sorted(out)


# ---------------------------------------------------------------- the course

def course_f(f, bound):
    op = f[0]
    if op == "p":
        n = len(f) - 2
        if n not in (1, 2):
            raise Unsupported(f"{n}-place predicate {f[1]} (the course has p1 and p2 only)")
        return f"(p{n} {f[1]} " + " ".join(course_t(t, bound) for t in f[2:]) + ")"
    if op == "not":
        return f"(neg {course_f(f[1], bound)})"
    if op in ("and", "or"):
        return f"({op} {course_f(f[1], bound)} {course_f(f[2], bound)})"
    if op == "imp":
        return f"(impl {course_f(f[1], bound)} {course_f(f[2], bound)})"
    if op in ("all", "ex"):
        v, s, body = quant(f)
        inner = course_f(body, bound | {v})
        if s is None:
            q = "forall" if op == "all" else "exists"
            return f"({q} v_{v}\\ {inner})"
        q = "sall" if op == "all" else "sex"
        return f"({q} {s} v_{v}\\ {inner})"
    if op == "pron":
        return f"(pron ref_{f[1]} {f[3]} v_{f[2]}\\ {course_f(f[4], bound | {f[2]})})"
    if op == "ind":
        return f"(sexi ref_{f[1]} {f[3]} v_{f[2]}\\ {course_f(f[4], bound | {f[2]})})"
    if op == "eq":
        return f"(eq {course_t(f[1], bound)} {course_t(f[2], bound)})"
    raise ValueError(f)


def course_t(t, bound):
    if isinstance(t, list):
        return f"(descr v_{t[1]}\\ {course_f(t[2], bound | {t[1]})})"
    return "v_" + t if t in bound else f"(const {t})"


def sort_facts(c: Case) -> list:
    """The unary sort facts, asserted before the sentences."""
    return [f"(p {s} {n})" for n, s in sorted(c.decls.items())]


def course_program(c: Case, mode: str) -> str:
    forms, preds, consts, refs = signature(c)
    facts = [parse(x) for x in sort_facts(c)]
    names = sorted(set(preds) | consts | set(sorts_of(c)) | {f"ref_{r}" for r in refs})
    lst = "[" + ", ".join(course_f(f, frozenset()) for f in facts + forms) + "]"
    lines = []
    if c.sorted or refs:
        lines.append("accumulate course_tm.")      # before fol: see course_tm.elpi
    lines += ["accumulate fol.", "accumulate course_show."]
    lines += [f"type {n} id." for n in names]
    if mode == "models":
        body = f"call {lst}"
    elif mode == "ask":
        body = f"cask {lst} {course_f(parse(c.ask), frozenset())}"
    elif mode == "who":
        v, q = c.who
        qf = course_f(parse(q), frozenset([v]))
        cs = "[" + ", ".join(sorted(consts)) + "]"
        body = f"cwho {lst} (v_{v}\\ {qf}) {cs}"
    else:
        raise ValueError(mode)
    lines += ["type main prop.", f"main :- {body}."]
    return "\n".join(lines) + "\n"


# ---------------------------------------------------------------- GLIF

def glif_f(f, bound):
    op = f[0]
    if op == "p":
        n = len(f) - 2
        if n > 2:
            raise Unsupported(f"{n}-place predicate")
        return f"(p{n}app {f[1]}" + "".join(" " + glif_t(t, bound) for t in f[2:]) + ")"
    if op == "not":
        return f"(lnot {glif_f(f[1], bound)})"
    if op in ("and", "or"):
        return f"(l{op} {glif_f(f[1], bound)} {glif_f(f[2], bound)})"
    if op == "imp":
        return f"(limpl {glif_f(f[1], bound)} {glif_f(f[2], bound)})"
    if op in ("all", "ex"):
        v, s, body = quant(f)
        inner = glif_f(body, bound | {v})
        if s is None:
            q = "lforall" if op == "all" else "lexists"
            return f"({q} v_{v}\\ {inner})"
        q = "lsall" if op == "all" else "lsex"
        return f"({q} {s} v_{v}\\ {inner})"
    if op == "pron":
        return f"(lpron ref_{f[1]} {f[3]} v_{f[2]}\\ {glif_f(f[4], bound | {f[2]})})"
    if op == "ind":
        return f"(lsexi ref_{f[1]} {f[3]} v_{f[2]}\\ {glif_f(f[4], bound | {f[2]})})"
    if op == "eq":
        raise Unsupported("equality (GLIF's logic has none)")
    raise ValueError(f)


def glif_t(t, bound):
    if isinstance(t, list):
        raise Unsupported("definite description (GLIF's logic has none)")
    return "v_" + t if t in bound else t


def glif_program(c: Case, mode: str) -> str:
    forms, preds, consts, refs = signature(c)
    facts = [parse(x) for x in sort_facts(c)]
    for s in sorts_of(c):
        preds.setdefault(s, set()).add(1)
    for r in refs:
        preds.setdefault(f"ref_{r}", set()).add(1)
    lst = "[" + ", ".join(glif_f(f, frozenset()) for f in facts + forms) + "]"
    lines = []
    if c.sorted or refs:
        lines.append("accumulate glif_tm.")        # before tableau: see glif_tm.elpi
    lines += ["accumulate tableau.", "accumulate util.", "accumulate glif_show."]
    lines += [f"type {n} term." for n in sorted(consts)]
    for p, ars in sorted(preds.items()):
        for a in sorted(ars):
            lines.append(f"type {p} pred{a}.")
    if mode == "models":
        body = f"gall {lst}"
    elif mode == "ask":
        body = f"gask {lst} {glif_f(parse(c.ask), frozenset())}"
    elif mode == "who":
        v, q = c.who
        qf = glif_f(parse(q), frozenset([v]))
        cs = "[" + ", ".join(sorted(consts)) + "]"
        body = f"gwho {lst} (v_{v}\\ {qf}) {cs}"
    else:
        raise ValueError(mode)
    lines += [f"main :- {body}."]
    return "\n".join(lines) + "\n"


# ---------------------------------------------------------------- running elpi

@dataclass
class Run:
    status: str
    lines: list
    reason: str = ""


def run_elpi(system: str, c: Case, mode: str, cfg: dict, workdir: Path, timeout: float) -> Run:
    try:
        prog = course_program(c, mode) if system == "course" else glif_program(c, mode)
    except Unsupported as e:
        return Run("unsupported", [], str(e))
    path = workdir / f"{c.id}.{system}.{mode}.elpi"
    path.write_text(prog)
    # GLIF needs elpi 1.20; so does the course with an overlay: elpi 4.1.1
    # type-checks each accumulated unit before the next, and the overlay, which
    # must come first, cannot see fol's types then.  The course gives the same
    # models on both versions (checked 2026-11-25).
    overlay = c.sorted or bool(signature(c)[3])
    elpi = cfg["elpi"] if system == "course" and not overlay else cfg["elpi_old"]
    inc = cfg["course"] if system == "course" else cfg["glif"]
    # HERE before the implementation's directory: the overlays and drivers
    cmd = [elpi, "-I", str(HERE), "-I", inc, "-test", str(path)]
    lines, status = [], "ok"
    proc = subprocess.Popen(cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True,
                            cwd=str(workdir))
    timer = threading.Timer(timeout, proc.kill)
    timer.start()
    try:
        for line in proc.stdout:
            line = line.rstrip("\n")
            if line.startswith(("MODEL", "END", "ANSWER", "WHO")) or "preprocessing failed" in line \
                    or "rror" in line:
                lines.append(line)
                if len(lines) > MAX_LINES:
                    proc.kill()
                    status = "too-many"
                    break
        proc.wait()
    finally:
        alive = timer.is_alive()
        timer.cancel()
    if not alive and status == "ok":
        status = "timeout"
    if any("rror" in line for line in lines):
        status = "error"
    if any("preprocessing failed" in line for line in lines):
        status = "preprocessing-failed"
    if mode == "models" and status == "ok" and "END" not in lines:
        status = "no-end"
    return Run(status, lines)


# ---------------------------------------------------------------- models and readings

WIT = re.compile(r"w#\d+")


def canon(lits) -> tuple:
    """A model with its witnesses renamed c1, c2, ... (the smallest renaming)."""
    lits = sorted(set(lits))
    wits = sorted(set(WIT.findall(" ".join(lits))), key=lambda w: int(w[2:]))
    if not wits:
        return tuple(lits)
    best = None
    perms = itertools.permutations(range(len(wits))) if len(wits) <= 6 else [range(len(wits))]
    for perm in perms:
        m = {w: f"c{perm[i] + 1}" for i, w in enumerate(wits)}
        cand = tuple(sorted(WIT.sub(lambda x: m[x.group(0)], lit) for lit in lits))
        if best is None or cand < best:
            best = cand
    return best


def models_of(run: Run, prefix="MODEL ") -> list:
    out = []
    for line in run.lines:
        if line.startswith(prefix):
            body = line[len(prefix):].strip()
            out.append(canon([x.strip() for x in body.split(" ; ")] if body else []))
    return out


def readings_of(models, ref_ids) -> dict:
    """{ID: set of individuals} from the ``ref_ID`` facts; a witness is ``new``."""
    out = {r: set() for r in ref_ids}
    pat = re.compile(r"^\+\(p ref_(\S+) (\S+)\)$")
    for m in models:
        for lit in m:
            hit = pat.match(lit)
            if hit and hit.group(1) in out:
                x = hit.group(2)
                out[hit.group(1)].add("new" if re.fullmatch(r"(c\d+|w#\d+)", x) else x)
    return out


# ---------------------------------------------------------------- the AIDA document

def aida_stmt(f, bound, params=None):
    """An AIDA statement; ``params`` maps bound variables to ``?x`` parameters."""
    params = params or {}
    op = f[0]
    if op == "p":
        args = "".join(f" [{params.get(t, t)}]" for t in f[2:])
        return f"{f[1]}{args}"
    if op == "not":
        return f"~({aida_stmt(f[1], bound, params)})"
    if op == "and":
        return f"({aida_stmt(f[1], bound, params)}) - ~({aida_stmt(f[2], bound, params)})"
    if op == "or":
        return f"(~({aida_stmt(f[1], bound, params)})) -> ({aida_stmt(f[2], bound, params)})"
    if op == "imp":
        return f"({aida_stmt(f[1], bound, params)}) -> ({aida_stmt(f[2], bound, params)})"
    if op in ("all", "ex"):
        v, s, body = quant(f)
        if s is None:
            raise Unsupported("unsorted quantifier")
        q = "forall" if op == "all" else "exists"
        return f"({q} {v}:{s}, {aida_stmt(body, bound | {v}, params)})"
    raise Unsupported(f"{op} inside a statement")


def _chain(f):
    """The pronouns and indefinites at the head of a sentence, and its body."""
    heads = []
    while isinstance(f, list) and f[0] in ("pron", "ind"):
        heads.append(f)
        f = f[4]
    return heads, f


def aida_document(c: Case) -> tuple[str, dict]:
    """The document and {ID: argument name} of its pronouns and indefinites."""
    forms, preds, consts, refs = signature(c)
    lines = ["lk.", "pipeline unfolded."]
    sorts = sorts_of(c)
    if not sorts:
        raise Unsupported("an unsorted case")
    lines.append(f"declare {', '.join(sorts)} : type.")
    by_sort = {}
    for n, s in sorted(c.decls.items()):
        by_sort.setdefault(s, []).append(n)
    for s, ns in by_sort.items():
        lines.append(f"declare {', '.join(ns)} : {s}.")
    arg_sorts = _predicate_sorts(c, forms)
    for p, ss in sorted(arg_sorts.items()):
        lines.append(f"declare {p} : {' -> '.join(ss + ['bool'])}.")
    owners = {}
    for i, f in enumerate(forms):
        name = f"s{i + 1}"
        strict = i in c.strict
        heads, body = _chain(f)
        if heads:
            refs_txt = ",".join(("?" if h[0] == "pron" else "!") + f"{h[1]}:{h[3]}" for h in heads)
            stmt = aida_stmt(body, frozenset(h[2] for h in heads))
            for h in reversed(heads):
                stmt = f"exists {h[2]}:{h[3]}, {stmt}"
            lines.append(f"argument {name} : [{refs_txt}] {stmt}.")
            for h in heads:
                sig = "?" if h[0] == "pron" else "!"
                lines.append(f"elim [{sig}{h[1]}].")
                owners[h[1]] = name
            lines += ["by default.", "dixi."]
            continue
        if f[0] == "all" and len(f) == 4 and _has_ind(f):
            # every S x ... an indefinite inside: a universal written with a binder
            lines += _universal_with_indefinite(name, f, owners)
            continue
        if f[0] == "all" and len(f) == 4:
            lines += _generic(name, f, strict, i)
            continue
        if f[0] == "not":
            stmt = aida_stmt(f[1], frozenset())
            if strict:                             # a strict denial (as counter_instance.fspy)
                lines += [f"deny d{i + 1} : ({stmt}).", f"counterargument {name} : {stmt}.",
                          f"moxia d{i + 1}.", "dixi."]
            else:
                lines += [f"counterargument {name} : {stmt}.", "by default.", "dixi."]
            continue
        stmt = aida_stmt(f, frozenset())
        if strict:                                 # a strict fact: a declared axiom
            lines += [f"declare f{i + 1} : ({stmt}).", f"argument {name} : {stmt}.",
                      f"axiom f{i + 1}.", "dixi."]
        else:
            lines += [f"argument {name} : {stmt}.", "by default.", "dixi."]
    return "\n".join(lines) + "\n", owners


def _has_ind(f):
    if not isinstance(f, list):
        return False
    return f[0] == "ind" or any(_has_ind(g) for g in f[1:])


def _universal_with_indefinite(name, f, owners):
    v, s, body = quant(f)
    if body[0] != "imp" or body[2][0] != "ind":
        raise Unsupported("a universal with an indefinite other than 'every S x, A -> an S y, B'")
    ind = body[2]
    stmt = (f"(forall {v}:{s}, ({aida_stmt(body[1], frozenset({v}))}) -> "
            f"(exists {ind[2]}:{ind[3]}, {aida_stmt(ind[4], frozenset({v, ind[2]}))}))")
    owners[ind[1]] = name
    return [f"argument {name} : [!{ind[1]}:{ind[3]}] {stmt}.", f"elim {v}.", "elim h.",
            f"elim [!{ind[1]}].", "by default.", "dixi."]


def _generic(name, f, strict, i):
    """General knowledge: a ``?`` parameter argument, presumed or strict."""
    v, s, body = quant(f)
    params = {v: f"?{v}"}
    if body[0] == "not":
        inner = aida_stmt(body[1], frozenset({v}), params)
        if not strict:
            return [f"counterargument {name} : {inner}.", "by default.", "dixi."]
        ax = f"ax{i + 1}"
        closed = aida_stmt(body[1], frozenset({v}))
        return [f"declare {ax} : (forall {v}:{s}, ({closed}) -> false).",
                f"counterargument {name} : {inner}.",
                f"cut (forall {v}:{s}, ({closed}) -> false) h.", f"axiom {ax}.",
                f"elim [?{v}].", "elim.", "axiom.", "elim.", "dixi."]
    if body[0] in ("imp", "or"):
        raise Unsupported("a general rule with a premise (no AIDA spelling generated yet)")
    stmt = aida_stmt(body, frozenset({v}), params)
    if not strict:
        return [f"argument {name} : {stmt}.", "by default.", "dixi."]
    ax = f"ax{i + 1}"
    closed = aida_stmt(body, frozenset({v}))
    return [f"declare {ax} : (forall {v}:{s}, {closed}).", f"argument {name} : {stmt}.",
            f"cut (forall {v}:{s}, {closed}) h.", f"axiom {ax}.", f"elim [?{v}].", "axiom.", "dixi."]


def _predicate_sorts(c: Case, forms) -> dict:
    """The argument sorts of each predicate, from constants' and variables' sorts."""
    out = {}

    def walk(f, env):
        op = f[0]
        if op == "p":
            ss = []
            for t in f[2:]:
                s = env.get(t) or c.decls.get(t)
                if s is None:
                    raise Unsupported(f"no sort for {t} in {f}")
                ss.append(s)
            if f[1] in out and out[f[1]] != ss:
                raise Unsupported(f"predicate {f[1]} used at sorts {out[f[1]]} and {ss}")
            out[f[1]] = ss
        elif op == "not":
            walk(f[1], env)
        elif op in ("and", "or", "imp"):
            walk(f[1], env)
            walk(f[2], env)
        elif op in ("all", "ex"):
            v, s, body = quant(f)
            walk(body, {**env, v: s})
        elif op in ("pron", "ind"):
            walk(f[4], {**env, f[2]: f[3]})
        else:
            raise Unsupported(op)
    for f in forms:
        walk(f, {})
    return out
