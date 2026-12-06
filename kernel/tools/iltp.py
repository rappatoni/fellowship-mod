#!/usr/bin/env python3
"""Corpus scripts from the ILTP library (propositional part).

    kernel/tools/iltp.py fetch CACHE_DIR
    kernel/tools/iltp.py generate ILTP_DIR OUT_DIR [--max-nodes N] [--budget STEPS] [--jobs N]

ILTP (Raths, Otten, Kreitz; https://www.iltp.de) collects TPTP problems
with their status in intuitionistic logic as well as in classical logic.
Problems state propositions; they come without proofs, and Fellowship
has no proof search, so this tool finds the proofs itself:

1. ``fetch`` downloads ILTP-v1.1.2-propositional.tar.gz into CACHE_DIR,
   checks its SHA-256 against the pinned one, and unpacks it.  The library
   is not committed (it is third-party data); ``make kernel-corpus`` fetches
   it into ``kernel/corpus-full/`` when it is missing.
2. ``generate`` translates each problem into Fellowship's implicational
   fragment (``->``, ``false``, ``true``).  Conjunction, equivalence,
   negation, and disjunction in an antecedent are removed by
   intuitionistically valid equivalences (``(A /\\ B) -> C`` is
   ``A -> B -> C``; ``A -> (B /\\ C)`` splits into two statements;
   ``(A \\/ B) -> C`` splits into ``A -> C`` and ``B -> C``; ``~A`` is
   ``A -> false``), so the problem holds, in either logic, exactly when
   every part holds.  A problem with a disjunction in a positive position
   cannot be written so and is skipped.  Axioms become declared axioms.
3. For each part it decides the statement and finds a proof, within a
   budget of search steps (not of time, so that every machine gives the
   same result): classically with G3c, intuitionistically with Dyckhoff's
   contraction-free G4ip (its proof returned as an LJ proof with cuts),
   each with and without ex falso.  A proof becomes Fellowship steps: an
   active formula changes by a cut whose context closes on a conclusion; a
   hypothesis is used by a cut whose term closes on it.
4. Each proof found is written as a corpus script run in all four logics
   (``lk``, ``lj``, ``lk-minimal``, ``lj-minimal``): the classical proof of
   a statement that is not intuitionistically valid is thereby replayed in
   ``lj``, where Fellowship refuses the step that needs a dropped
   conclusion; a proof using ex falso is refused in minimal logic.  For a
   proved statement ``T`` an antitheorem of ``T -> false`` is written too
   (its refutation side).  The statuses ILTP gives are compared with the
   provers' verdicts in OUT_DIR/REPORT.org.
"""
import argparse
import hashlib
import json
import re
import shutil
import sys
import tarfile
import urllib.request
from pathlib import Path

URL = "https://www.iltp.de/download/ILTP-v1.1.2-propositional.tar.gz"
SHA256 = "4931b81fcaacb96f3c5a118069658cd345903a3e3c834b08bf67f5d279673ee3"
NAME = "ILTP-v1.1.2-propositional"


# -- fetch ---------------------------------------------------------------------------

def fetch(cache: Path) -> Path:
    cache.mkdir(parents=True, exist_ok=True)
    target = cache / NAME
    if target.is_dir():
        return target
    archive = cache / f"{NAME}.tar.gz"
    if not archive.exists():
        request = urllib.request.Request(URL, headers={"User-Agent": "curl/8"})
        with urllib.request.urlopen(request, timeout=120) as response, archive.open("wb") as out:
            shutil.copyfileobj(response, out)
    digest = hashlib.sha256(archive.read_bytes()).hexdigest()
    if digest != SHA256:
        raise SystemExit(f"{archive}: SHA-256 {digest}, expected {SHA256}")
    with tarfile.open(archive) as tar:
        for member in tar.getmembers():          # data only: no links, no absolute paths
            if member.issym() or member.islnk() or member.name.startswith("/") or ".." in member.name:
                raise SystemExit(f"refusing archive member {member.name}")
        tar.extractall(cache, filter="data")
    return target


# -- TPTP fof, propositional ------------------------------------------------------------

_TOKEN = re.compile(r"\s*(<=>|<~>|=>|<=|~\||~&|[()~&|,]|\$true|\$false|[a-z][A-Za-z0-9_]*|[A-Z][A-Za-z0-9_]*|\S)")


def tokens(text):
    pos, out = 0, []
    while pos < len(text):
        m = _TOKEN.match(text, pos)
        if not m:
            break
        if m.group(1).strip():
            out.append(m.group(1))
        pos = m.end()
    return out


class Parser:
    """Binary connectives of TPTP's fof without precedence between them:
    TPTP requires parentheses, so a flat left-to-right reading suffices."""

    def __init__(self, toks):
        self.toks, self.i = toks, 0

    def peek(self):
        return self.toks[self.i] if self.i < len(self.toks) else None

    def take(self, expected=None):
        tok = self.peek()
        if expected is not None and tok != expected:
            raise ValueError(f"expected {expected}, got {tok}")
        self.i += 1
        return tok

    def formula(self):
        left = self.unary()
        op = self.peek()
        if op in ("<=>", "<~>", "=>", "<=", "~|", "~&"):
            self.take()
            return (op, left, self.unary())
        if op in ("&", "|"):
            while self.peek() == op:
                self.take()
                left = (op, left, self.unary())
        return left

    def unary(self):
        tok = self.take()
        if tok == "~":
            return ("~", self.unary())
        if tok == "(":
            f = self.formula()
            self.take(")")
            return f
        if tok == "$true":
            return ("true",)
        if tok == "$false":
            return ("false",)
        if re.match(r"[a-z]", tok):
            return ("atom", tok)
        raise ValueError(f"not propositional: {tok}")


def problem(path: Path):
    text = path.read_text(encoding="latin-1")
    status = re.search(r"^% Status\s*:\s*(\S+)", text, re.M)
    istatus = re.search(r"^% Status \(intuit\.\)\s*:\s*(\S+)", text, re.M)
    body = "\n".join(l for l in text.splitlines() if not l.lstrip().startswith("%"))
    formulas = []
    for m in re.finditer(r"fof\(\s*([^,]+?)\s*,\s*([a-z_]+)\s*,(.*?)\)\s*\.\s*(?=fof\(|$)", body, re.S):
        name, role, f = m.groups()
        p = Parser(tokens(f))
        formula = p.formula()
        if p.peek() is not None:
            raise ValueError(f"trailing tokens in {name}")
        formulas.append((name.strip(), role, formula))
    return {"status": status.group(1) if status else None,
            "istatus": istatus.group(1) if istatus else None, "formulas": formulas}


# -- translation into the implicational fragment ------------------------------------------

class NotRepresentable(Exception):
    pass


#: The expansion of nested equivalences and disjunctions can grow
#: exponentially; past this many formulas a problem is skipped.
MAX_PARTS = 64


def raw_size(f):
    return 1 + sum(raw_size(x) for x in f[1:] if isinstance(x, tuple))


#: ... and past this many nodes in all (nested equivalences keep the
#: number of formulas small while their size doubles at each level).
MAX_EXPANDED_NODES = 4000


def capped(formulas):
    if len(formulas) > MAX_PARTS:
        raise NotRepresentable("expansion too large")
    total = 0
    for f in formulas:
        for x in (f if isinstance(f, list) else [f]):
            total += size(x)
            if total > MAX_EXPANDED_NODES:
                raise NotRepresentable("expansion too large")
    return formulas


def imp(a, b):
    return ("imp", a, b)


def chain(premises, goal):
    for p in reversed(premises):
        goal = imp(p, goal)
    return goal


def pos(f):
    """Implicational formulas whose conjunction is equivalent to f."""
    return capped(_pos(f))


def _pos(f):
    k = f[0]
    if k in ("atom", "true", "false"):
        return [f]
    if k == "&":
        return pos(f[1]) + pos(f[2])
    if k == "|":
        if f[1] == ("false",):
            return pos(f[2])
        if f[2] == ("false",):
            return pos(f[1])
        raise NotRepresentable("a disjunction in a positive position")
    if k == "=>":
        return capped([chain(ps, b) for ps in ante(f[1]) for b in pos(f[2])])
    if k == "<=":
        return pos(("=>", f[2], f[1]))
    if k == "<=>":
        return pos(("=>", f[1], f[2])) + pos(("=>", f[2], f[1]))
    if k == "~":
        return pos(("=>", f[1], ("false",)))
    if k == "<~>":
        return pos(("=>", ("<=>", f[1], f[2]), ("false",)))
    if k == "~|":
        return pos(("=>", ("|", f[1], f[2]), ("false",)))
    if k == "~&":
        return pos(("=>", ("&", f[1], f[2]), ("false",)))
    raise NotRepresentable(f"connective {k}")


def ante(f):
    """Alternatives (a disjunction) of premise lists (each a conjunction)
    equivalent to f as an antecedent."""
    return capped(_ante(f))


def _ante(f):
    k = f[0]
    if k == "true":
        return [[]]
    if k in ("atom", "false"):
        return [[f]]
    if k == "&":
        return capped([a + b for a in ante(f[1]) for b in ante(f[2])])
    if k == "|":
        return capped(ante(f[1]) + ante(f[2]))
    return [pos(f)]


def size(f):
    return 1 if f[0] != "imp" else 1 + size(f[1]) + size(f[2])


def atoms(f, acc):
    if f[0] == "atom":
        acc.add(f[1])
    elif f[0] == "imp":
        atoms(f[1], acc)
        atoms(f[2], acc)
    return acc


def show(f, top=True):
    """Fellowship's command syntax."""
    k = f[0]
    if k == "atom":
        return f[1]
    if k in ("true", "false"):
        return k
    text = f"{show(f[1], False)} -> {show(f[2], True)}"
    return text if top else f"({text})"


# -- proof search ---------------------------------------------------------------------------

class Budget(Exception):
    pass


class StepBudget:
    """A budget of search steps: the same input gives the same result on
    every machine (a time budget would not)."""

    def __init__(self, n):
        self.left = n

    def spend(self):
        self.left -= 1
        if self.left < 0:
            raise Budget


def ordered(formulas):
    """A fixed order on a set of formulas: Python's set order follows string
    hashing, which differs from process to process."""
    return sorted(formulas, key=lambda f: (size(f), repr(f)))


def prove_classical(gamma, delta, minimal, budget):
    """A G3c proof of gamma |- delta (frozensets), or None."""
    budget.spend()
    for f in ordered(gamma & delta):
        if f[0] in ("atom", "false"):
            return ("ax", f)
    if not minimal and ("false",) in gamma:
        return ("botL",)
    if ("true",) in delta:
        return ("topR",)
    for f in ordered(delta):
        if f[0] == "imp":
            sub = prove_classical(gamma | {f[1]}, (delta - {f}) | {f[2]}, minimal, budget)
            return ("impR", f, sub) if sub else None
    for f in ordered(gamma):
        if f[0] == "imp":
            rest = gamma - {f}
            left = prove_classical(rest, delta | {f[1]}, minimal, budget)
            if not left:
                return None
            right = prove_classical(rest | {f[2]}, delta, minimal, budget)
            return ("impL", f, left, right) if right else None
    return None


def prove_intuitionistic(gamma, goal, minimal, budget, memo=None):
    """An LJ proof of gamma |- goal, or None, found with Dyckhoff's
    contraction-free calculus G4ip (terminating without a loop check; every
    rule but the left premise of the rule for (C -> D) -> B is invertible).
    The G4ip proof is returned as an LJ proof: its rule for (C -> D) -> B
    becomes a left implication whose term premise cuts on D -> B.  In
    minimal logic false is an atom."""
    if memo is None:
        memo = {}
    key = (gamma, goal)
    if key in memo:
        return memo[key]
    budget.spend()
    memo[key] = None                     # G4ip terminates; this only guards re-entry
    memo[key] = result = _g4ip(gamma, goal, minimal, budget, memo)
    return result


def _atomic(f, minimal):
    return f[0] == "atom" or (minimal and f[0] == "false")


def _g4ip(gamma, goal, minimal, budget, memo):
    def again(g, c):
        return prove_intuitionistic(g, c, minimal, budget, memo)
    if goal in gamma and (_atomic(goal, minimal) or goal[0] == "false"):
        return ("ax", goal)
    if not minimal and ("false",) in gamma:
        return ("botL",)
    if goal == ("true",):
        return ("topR",)
    if goal[0] == "imp":
        sub = again(gamma | {goal[1]}, goal[2])
        return ("impR", goal, sub) if sub else None
    # invertible left rules
    for f in ordered(gamma):
        if f[0] != "imp":
            continue
        a, b = f[1], f[2]
        if a == ("true",):
            sub = again((gamma - {f}) | {b}, goal)
            return ("impL", f, ("topR",), sub) if sub else None
        if a == ("false",) and not minimal:
            return again(gamma - {f}, goal)          # never usable: weakened
        if _atomic(a, minimal) and a in gamma:
            sub = again((gamma - {f}) | {b}, goal)
            return ("impL", f, ("ax", a), sub) if sub else None
    # (C -> D) -> B: the left premise is not invertible, the right one is
    for f in ordered(f for f in gamma if f[0] == "imp" and f[1][0] == "imp"):
        cd, b = f[1], f[2]
        db = imp(cd[2], b)
        rest = gamma - {f}
        left = again(rest | {db}, cd)
        if not left:
            continue
        right = again(rest | {b}, goal)
        if not right:
            return None
        # LJ: gamma, f |- D -> B by  \d. f (\c. d), cut against the G4ip left premise
        derive_db = ("impR", db, ("impL", f, ("impR", cd, ("ax", cd[2])), ("ax", b)))
        return ("impL", f, ("cut", db, derive_db, left), right)
    return None


PROOF_KINDS = ("ax", "botL", "topR", "impR", "impL", "cut")


def uses_bot(proof):
    """Whether a proof uses ex falso (refused in minimal logic)."""
    return proof[0] == "botL" or any(uses_bot(p) for p in proof[2:]
                                     if isinstance(p, tuple) and p and p[0] in PROOF_KINDS)


# -- proofs as Fellowship steps -------------------------------------------------------------

class Steps:
    def __init__(self, hyps):
        self.out, self.n = [], 0
        self.hyps = dict(hyps)          # formula -> name (axioms included)

    def fresh(self, base):
        self.n += 1
        return f"{base}{self.n}"

    def emit(self, proof, active, concl):
        """Steps for ``proof`` at a goal proving ``active``, with the named
        conclusions ``concl`` (formula -> name; the classical ones)."""
        kind = proof[0]
        if kind == "ax":
            p = proof[1]
            if p == active:
                self.out.append(f"axiom {self.hyps[p]}.")
            else:                                   # p is a conclusion: switch to it
                y = self.fresh("y")
                self.out += [f"cut ({show(p)}) {y}.", f"axiom {self.hyps[p]}.", f"axiom {concl[p]}."]
        elif kind == "botL":
            y = self.fresh("y")
            self.out += [f"cut (false) {y}.", f"axiom {self.hyps[('false',)]}.", "elim."]
        elif kind == "topR":
            if active == ("true",):
                self.out.append("elim.")
            else:
                y = self.fresh("y")
                self.out += [f"cut (true) {y}.", "elim.", f"axiom {concl[('true',)]}."]
        elif kind == "impR":
            f, sub = proof[1], proof[2]
            pending = None
            if f != active:                         # switch the active formula to f
                y = self.fresh("y")
                self.out.append(f"cut ({show(f)}) {y}.")
                pending = concl[f]
                concl = dict(concl)
                concl[active] = y
                concl.pop(f, None)
            h = self.fresh("h")                     # a binder needs a fresh name
            self.out.append(f"elim {h}.")
            hyps_before = dict(self.hyps)
            self.hyps.setdefault(f[1], h)
            self.emit(sub, f[2], concl)
            self.hyps = hyps_before
            if pending:
                self.out.append(f"axiom {pending}.")
        elif kind == "cut":
            # a lemma f: prove it, then take it as a hypothesis and prove the
            # active formula again, closing on the conclusion y
            f, lemma, cont = proof[1], proof[2], proof[3]
            y = self.fresh("y")
            self.out.append(f"cut ({show(f)}) {y}.")
            concl_lemma = dict(concl)
            concl_lemma[active] = y
            self.emit(lemma, f, concl_lemma)
            x = self.fresh("x")
            self.out.append(f"cut ({show(active)}) {x}.")
            hyps_before = dict(self.hyps)
            self.hyps.setdefault(f, x)
            concl_cont = dict(concl)
            concl_cont.setdefault(active, y)
            self.emit(cont, active, concl_cont)
            self.hyps = hyps_before
            self.out.append(f"axiom {y}.")
        elif kind == "impL":
            f, left, right = proof[1], proof[2], proof[3]
            y = self.fresh("y")
            self.out += [f"cut ({show(f)}) {y}.", f"axiom {self.hyps[f]}.", "elim."]
            # the term premise of the left rule: prove f[1]; the old active
            # formula is the conclusion y (lk; lj drops it)
            concl_left = dict(concl)
            concl_left[active] = y
            self.emit(left, f[1], concl_left)
            # the context premise: f[2] on the left; take it as a hypothesis and
            # prove the old active formula again, closing on y
            x = self.fresh("x")
            self.out.append(f"cut ({show(active)}) {x}.")
            hyps_before = dict(self.hyps)
            self.hyps.setdefault(f[2], x)
            concl_right = dict(concl)
            concl_right.setdefault(active, y)
            self.emit(right, active, concl_right)
            self.hyps = hyps_before
            self.out.append(f"axiom {y}.")
        return self.out


def proof_steps(proof, statement, axioms, conclusions=()):
    hyps = {f: name for name, f in axioms}
    steps = Steps(hyps)
    return steps.emit(proof, statement, dict(conclusions))


# -- generate ---------------------------------------------------------------------------------

def generate(iltp: Path, out: Path, max_nodes: int, budget: int, jobs: int = 1):
    from concurrent.futures import ProcessPoolExecutor
    out.mkdir(parents=True, exist_ok=True)
    paths = sorted((iltp / "Problems").rglob("*.p"))
    with ProcessPoolExecutor(jobs) as pool:
        rows = list(pool.map(one_problem, paths, [out] * len(paths), [max_nodes] * len(paths),
                             [budget] * len(paths)))
    with (out / "problems.jsonl").open("w") as f:
        for r in rows:
            f.write(json.dumps(r) + "\n")
    report(rows, out)
    return rows


#: Proofs longer than this are not written: every step of a recorded
#: attempt returns the whole term, so a replay grows with the square.
MAX_STEPS = 200


def one_problem(path: Path, out: Path, max_nodes: int, budget: int) -> dict:
    sys.setrecursionlimit(20000)
    pname = path.stem.replace("+", "_").replace(".", "_")
    try:
        prob = problem(path)
    except ValueError as e:
        return {"problem": path.stem, "skipped": f"not read: {e}"}
    if sum(raw_size(phi) for _, _, phi in prob["formulas"]) > max_nodes:
        return {"problem": path.stem, "skipped": "too large", **prob_status(prob)}
    try:
        axioms = [f for name, role, phi in prob["formulas"] if role in ("axiom", "hypothesis")
                  for f in pos(phi)]
        goals = [f for name, role, phi in prob["formulas"] if role == "conjecture" for f in pos(phi)]
    except NotRepresentable as e:
        return {"problem": path.stem, "skipped": str(e), **prob_status(prob)}
    if not goals or sum(size(f) for f in axioms + goals) > max_nodes:
        return {"problem": path.stem, "skipped": "no conjecture" if not goals else "too large",
                **prob_status(prob)}
    names = sorted(set().union(*(atoms(f, set()) for f in axioms + goals)) - {"true", "false"})
    named_axioms = [(f"ax{i + 1}", f) for i, f in enumerate(axioms)]
    env = ([f"declare {', '.join('p_' + n for n in names)} : bool."] if names else []) + \
          [f"declare {n} : ({show(rename(f))})." for n, f in named_axioms]
    verdicts, too_long = [], 0
    for k, goal in enumerate(goals, 1):
        gamma = frozenset(axioms)
        results = {}
        # strongest first: a proof found again by a weaker search is written once, under
        # the strongest label (minimal intuitionistic, intuitionistic, minimal classical, classical)
        provers = {"classical": lambda m: prove_classical(gamma, frozenset({goal}), m, StepBudget(budget)),
                   "intuitionistic": lambda m: prove_intuitionistic(gamma, goal, m, StepBudget(budget))}
        for label, minimal in (("intuitionistic", True), ("intuitionistic", False),
                               ("classical", True), ("classical", False)):
            try:
                results[(label, minimal)] = provers[label](minimal)
            except (Budget, RecursionError):
                results[(label, minimal)] = "budget"
        verdicts.append({key[0] + (" minimal" if key[1] else ""): (
            "budget" if v == "budget" else bool(v)) for key, v in results.items()})
        written = set()
        for (label, minimal), proof in results.items():
            if not proof or proof == "budget":
                continue
            steps = proof_steps(rename_proof(proof), rename(goal), [(n, rename(f)) for n, f in named_axioms])
            key = tuple(steps)
            if key in written:
                continue
            if len(steps) > MAX_STEPS:
                too_long += 1
                continue
            written.add(key)
            tag = f"{label[0]}{'m' if minimal else ''}"
            goes = through(label, uses_bot(proof))
            invalid = [logic for logic, verdict in VERDICT.items() if verdicts[-1][verdict] is False]
            write_script(out / f"{pname}-{k}-{tag}.fsp", path, env, f"{pname}_{k}_{tag}",
                         rename(goal), steps, label, minimal, goes, invalid)
            write_refutation(out / f"{pname}-{k}-{tag}-anti.fsp", path, env, f"{pname}_{k}_{tag}_anti",
                             rename(goal), steps, label, minimal, goes, invalid)
    return {"problem": path.stem, "parts": len(goals), "verdicts": verdicts, "proofs_too_long": too_long,
            **prob_status(prob)}


def prob_status(prob):
    return {"status": prob["status"], "istatus": prob["istatus"]}


def rename(f):
    """Atoms take a prefix: TPTP names may clash with Fellowship's keywords."""
    if f[0] == "atom":
        return ("atom", "p_" + f[1])
    if f[0] == "imp":
        return imp(rename(f[1]), rename(f[2]))
    return f


def rename_proof(p):
    if not isinstance(p, tuple):
        return p
    return tuple(rename(x) if isinstance(x, tuple) and x and x[0] in ("atom", "imp", "true", "false")
                 else rename_proof(x) if isinstance(x, tuple) else x for x in p)


HEADER = "(* Generated by kernel/tools/iltp.py from ILTP {source} ({kind} proof{min}); not edited by hand. *)"

#: The verdict that decides each logic setting.
VERDICT = {"lk": "classical", "lj": "intuitionistic", "lk-minimal": "classical minimal",
           "lj-minimal": "intuitionistic minimal"}
#: Fellowship's refusal of qed while goals are left (SPEC Part D, Instr_misuse).
QED_REFUSED = "refused @instructions.ml:273 | Tut tut tut"
MINIMAL_UNDEF = "refused @tactics.ml:627 | Nothing to do in minimal logic."


def through(label, bot):
    """The logics in which every step of a proof is accepted: a classical
    proof needs lk (lj drops the conclusions it uses), a proof with ex falso
    needs full logic."""
    return [logic for logic in VERDICT
            if (label == "intuitionistic" or logic.startswith("lk")) and not (bot and logic.endswith("minimal"))]


def expectation(logics, what):
    return [f"(* expect[{' '.join(logics)}]: {what} *)"] if logics else []


def write_script(path, source, env, name, goal, steps, label, minimal, goes, invalid):
    """The proof in all four logics: qed is accepted where every step is
    (``goes``), and refused where the statement does not hold (``invalid``:
    no proof exists there, whatever was refused on the way); elsewhere
    Fellowship's answers are recorded without an expectation."""
    lines = [HEADER.format(source=source.name, kind=label, min=", without ex falso" if minimal else ""),
             "(* logics: lk lj lk-minimal lj-minimal *)", *env,
             "(* expect: accepted *)", f"theorem {name} : ({show(goal)}).", *steps,
             *expectation(goes, "accepted"), *expectation(invalid, QED_REFUSED), "qed."]
    path.write_text("\n".join(lines) + "\n")


def write_refutation(path, source, env, name, goal, steps, label, minimal, goes, invalid):
    """The antitheorem of goal -> false: the left implication, the proof of
    goal, then false on the left, which minimal logic refuses.  The statement
    goal -> false is refuted in a logic only if goal holds there and false
    can be eliminated, so qed is refused where goal does not hold and in
    minimal logic."""
    full = [logic for logic in goes if not logic.endswith("minimal")]
    lines = [HEADER.format(source=source.name, kind=label + " refutation of the negation",
                           min=", without ex falso" if minimal else ""),
             "(* logics: lk lj lk-minimal lj-minimal *)", *env,
             "(* expect: accepted *)", f"antitheorem {name} : ({show(imp(goal, ('false',)))}).",
             "(* expect: accepted *)", "elim.", *steps,
             *expectation(full, "accepted"),
             *expectation([logic for logic in goes if logic.endswith("minimal")], MINIMAL_UNDEF), "elim.",
             *expectation(full, "accepted"),
             *expectation(sorted(set(invalid) | {"lk-minimal", "lj-minimal"}, key=list(VERDICT).index),
                          QED_REFUSED), "qed."]
    path.write_text("\n".join(lines) + "\n")


def report(rows, out: Path):
    used = [r for r in rows if "verdicts" in r]
    agree = disagree = unknown = 0
    lines = ["#+title: ILTP problems in the corpus", "", "AI-generated by kernel/tools/iltp.py.", "",
             f"{len(rows)} problems; {len(used)} translated; {len(rows) - len(used)} skipped.", "",
             "| problem | status (classical) | status (intuit.) | parts | classical | intuitionistic | minimal (intuit.) |",
             "|---|---|---|---|---|---|---|"]
    for r in used:
        vs = r["verdicts"]
        def all_of(key):
            values = [v.get(key) for v in vs]
            return "budget" if "budget" in values else ("yes" if all(values) else "no")
        c, i, m = all_of("classical"), all_of("intuitionistic"), all_of("intuitionistic minimal")
        for mine, theirs in ((c, r["status"]), (i, r["istatus"])):
            if mine == "budget" or theirs not in ("Theorem", "Non-Theorem"):
                unknown += 1
            elif (mine == "yes") == (theirs == "Theorem"):
                agree += 1
            else:
                disagree += 1
        lines.append(f"| {r['problem']} | {r['status']} | {r['istatus']} | {r['parts']} | {c} | {i} | {m} |")
    skipped = {}
    for r in rows:
        if "skipped" in r:
            skipped[r["skipped"]] = skipped.get(r["skipped"], 0) + 1
    too_long = sum(r.get("proofs_too_long", 0) for r in rows)
    lines += ["", f"Verdicts against ILTP's statuses: {agree} agree, {disagree} disagree, {unknown} not decided "
              "(budget, or status open).", "", "Skipped: " + "; ".join(f"{k} ({v})" for k, v in sorted(skipped.items())),
              "", f"Proofs found but not written (more than {MAX_STEPS} steps): {too_long}."]
    (out / "REPORT.org").write_text("\n".join(lines) + "\n")


def main() -> int:
    sys.setrecursionlimit(20000)
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    sub = ap.add_subparsers(dest="command", required=True)
    f = sub.add_parser("fetch")
    f.add_argument("cache", type=Path)
    g = sub.add_parser("generate")
    g.add_argument("iltp", type=Path)
    g.add_argument("out", type=Path)
    g.add_argument("--max-nodes", type=int, default=120)
    g.add_argument("--budget", type=int, default=200000, help="search steps per prover and part")
    g.add_argument("--jobs", type=int, default=6)
    args = ap.parse_args()
    if args.command == "fetch":
        print(fetch(args.cache))
        return 0
    rows = generate(args.iltp, args.out, args.max_nodes, args.budget, args.jobs)
    print(f"{len(rows)} problems -> {args.out}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
