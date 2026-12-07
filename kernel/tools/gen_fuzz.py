"""Generated certificates for M4 (G2 review, condition 5): propositional and first-order
terms built with their Fellowship steps, one mutation in every odd seed, Fellowship the
oracle; counts per fragment, mutation kind and verdict.

    gen_fuzz.py KERNEL_BIN --count N [--start S] [--jobs J] --failures DIR [--fsp PATH]

Each seed builds a statement, a proof or refutation of it goal by goal, and the steps
that build exactly that term (SPEC Part B).  Propositions are `core/ac/prop.py` objects,
whose substitution is Fellowship's (M2's probes); a term and its steps are printed from
them.  Cut formulas are compound (an implication, a subtraction or a quantifier).  First-order seeds use sorts N, M, constants, a
function, predicates and quantifiers; an atom `P u` is closed by a cut against a declared
universal axiom (`ax_P : forall x:N, P x`, or `nax_P : forall x:N, P x -> false` on the
left), so every proof is closed.  Eigenvariables are often named like the bound names
`x`, `y`, `z`, and witnesses are often variables bound again in the body, so that the
instance renames a binder: such seeds are in the families "eigenvariable" (an
introduced variable) and "captured witness" (a witness, or an axiom's instance).

The first pass of a seed lists the places where a mutation fits; an odd seed then applies
one on a second pass with the same choices, the kind drawn first among those that fit
somewhere, then the place:
- leaf-missing, leaf-affine, leaf-other: a leaf names nothing, `_`, another axiom/denial;
- lj-dropped-conclusion: in lj, a refutation leaf names a conclusion lj has dropped (one
  of the leaf's formula when there is one);
- false-elim-minimal: in minimal logic, a refutation of `false` by `_F_`;
- binder-declared, binder-reuses-hypothesis, binder-reuses-conclusion: a binder named like
  a declared symbol, a visible hypothesis or a visible conclusion;
- variable-reused: a first-order binder named like a variable, hypothesis, conclusion or
  symbol in scope;
- witness-other-sort: a witness of sort M where N is asked for;
- annotation: a binder's annotation changed (Fellowship's steps carry none, so its
  acceptance of the steps is no evidence: the kernel must answer AnnotationMismatch);
- binder-left-out: a λ and its step left out: the term is ill-formed, the kernel must
  refuse it (any code, reported); Fellowship's answer to the shortened steps is reported
  beside.  Fellowship accepts them when the child is a cut whose conclusion is never used:
  its term then differs from the certificate's in the cut's annotation only.
The verdict is otherwise Fellowship's: its first refusal (by code) or the registration of
the closed statement.  A disagreement keeps the script, the certificate and the seed.
AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import argparse
import collections
import concurrent.futures
import hashlib
import random
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))
sys.path.insert(0, str(Path(__file__).resolve().parent))

from core.ac.prop import (  # noqa: E402
    BinOp, PApp, PBin, PFalse, PQuant, PSym, PTrue, Quantifier, SSym, TApp, TSym,
)
import reference  # noqa: E402
from replay_cert import payloads  # noqa: E402
from trace_to_cert import code_of  # noqa: E402

N = SSym("N")
BOUND = ["x", "y", "z"]


def bound_names(p) -> set:
    """The names bound anywhere in a proposition."""
    if isinstance(p, PQuant):
        return set(p.names) | bound_names(p.body)
    if isinstance(p, PBin):
        return bound_names(p.left) | bound_names(p.right)
    return set()


class Gen:
    def __init__(self, seed: int, mutation=None):
        self.rng = random.Random(seed)
        self.mrng = random.Random(seed * 7919 + 1)
        self.mutation = mutation          # (index, kind) or None
        self.opportunities = []           # (index, kinds) of the first pass
        self.applied = None
        self.capture = set()
        self.counter = 0
        self.commands = []
        self.fo = seed % 4 in (1, 2)      # half the seeds are first-order
        self.mode = self.rng.choice(("lk", "lj"))
        self.minimal = (not self.fo) and self.rng.choice((False, True))
        if self.fo:
            self.atoms = ["A", "B"]
            self.declared = {"N", "M", "c", "d", "m", "f", "P", "Q", "R", "A", "B"}
            self.env = ["declare N, M : type.", "declare c, d : N.", "declare m : M.", "declare f : N -> N.",
                        "declare P, Q : N -> bool.", "declare R : N -> N -> bool.", "declare A, B : bool."]
            for p in ("P", "Q"):
                self.env += [f"declare ax_{p} : (forall x:N, {p}[x]).", f"declare nax_{p} : (forall x:N, {p}[x] -> false)."]
            self.env += ["declare ax_R : (forall x:N, forall y:N, R[x][y]).",
                         "declare nax_R : (forall x:N, forall y:N, R[x][y] -> false)."]
        else:
            self.atoms = [f"P{i}_{self.rng.randrange(10000)}" for i in range(self.rng.randint(2, 5))]
            self.declared = set(self.atoms)
            self.env = [f"declare {', '.join(self.atoms)} : bool."]
        symbols = self.atoms + ["true", "false"]
        self.axioms = {s: f"a{i}" for i, s in enumerate(symbols)}
        self.denials = {s: f"d{i}" for i, s in enumerate(symbols)}
        self.env += [f"declare {n} : ({s})." for s, n in self.axioms.items()]
        self.env += [f"deny {n} : ({s})." for s, n in self.denials.items()]
        self.declared |= set(self.axioms.values()) | set(self.denials.values())

    # -- choices ------------------------------------------------------------------------
    def opportunity(self, kinds):
        kinds = [k for k in kinds if k]
        if not kinds:
            return None
        index = len(self.opportunities)
        self.opportunities.append((index, kinds))
        if self.mutation and self.mutation[0] == index and self.mutation[1] in kinds:
            self.applied = self.mutation[1]
            return self.mutation[1]
        return None

    def fresh(self, prefix, scope):
        self.counter += 1
        return f"{prefix}{self.counter}"

    def term_of_sort_n(self, xi, depth=1, prefer=()):
        vars_n = [v for v, s in xi if s == "N"]
        if prefer and self.rng.randrange(3):
            t = TSym(self.rng.choice(list(prefer)))
        else:
            t = self.rng.choice([TSym("c"), TSym("d")] + [TSym(v) for v in vars_n])
        if depth and self.rng.randrange(4) == 0:
            t = TApp(TSym("f"), t)
        return t

    def prop(self, depth, xi, bound=()):
        rng = self.rng
        if not depth or rng.randrange(5) == 0:
            if self.fo and rng.randrange(2):
                scope = list(xi) + [(b, "N") for b in bound]
                pred = rng.choice(["P", "Q", "R"])
                arg = self.term_of_sort_n(scope, prefer=bound)
                if pred == "R":
                    return PApp(PApp(PSym("R"), arg), self.term_of_sort_n(scope, prefer=bound))
                return PApp(PSym(pred), arg)
            return rng.choice([PSym(a) for a in self.atoms] + [PTrue(), PFalse()])
        if self.fo and rng.randrange(2) == 0:
            name = rng.choice(BOUND)
            q = rng.choice((Quantifier.FORALL, Quantifier.EXISTS))
            return PQuant(q, (name,), N, self.prop(depth - 1, xi, tuple(bound) + (name,)))
        op = rng.choice((BinOp.IMP, BinOp.MINUS))
        return PBin(self.prop(depth - 1, xi, bound), op, self.prop(depth - 1, xi, bound))

    def capture_shape(self):
        """`Q a:N, Q' b:N, φ(a, b)`, sometimes under `Q'' c:N`: instantiating `a` by a variable
        named `b` renames `b`."""
        rng = self.rng
        a, b = rng.sample(BOUND, 2)
        ta, tb = TSym(a), TSym(b)
        atoms = [PApp(PApp(PSym("R"), ta), tb), PApp(PApp(PSym("R"), tb), ta)]
        atoms += [PApp(PSym(q), t) for q in ("P", "Q") for t in (ta, tb)]
        body = rng.choice(atoms)
        if rng.randrange(2):
            body = PBin(body, rng.choice((BinOp.IMP, BinOp.MINUS)), rng.choice(atoms))
        quantifiers = (Quantifier.FORALL, Quantifier.EXISTS)
        shape = PQuant(rng.choice(quantifiers), (a,), N, PQuant(rng.choice(quantifiers), (b,), N, body))
        if rng.randrange(2):
            # a variable introduced outside, so that the witness for `a` can be a variable
            # the binder `b` would capture
            c = next(n for n in BOUND if n not in (a, b))
            shape = PQuant(rng.choice(quantifiers), (c,), N, shape)
        return shape

    # -- building ----------------------------------------------------------------------
    def leaf(self, name, proof, p, s):
        kinds = ["leaf-missing", "leaf-affine"]
        if isinstance(p, PSym) or isinstance(p, (PTrue, PFalse)):
            kinds.append("leaf-other")
        if not proof and self.mode == "lj" and s["dropped"]:
            kinds.append("lj-dropped-conclusion")
        if not proof and self.minimal and isinstance(p, PFalse):
            kinds.append("false-elim-minimal")
        k = self.opportunity(kinds)
        if k == "leaf-missing":
            name = "missing"
        elif k == "leaf-affine":
            name = "_"
        elif k == "leaf-other":
            table = self.axioms if proof else self.denials
            others = [n for sym, n in table.items() if sym != str(p)]
            name = self.mrng.choice(others)
        elif k == "lj-dropped-conclusion":
            # one with the leaf's formula if there is one: then lj's dropping is the only fault
            same = [n for q, n in s["dropped"] if str(q) == str(p)]
            name = self.mrng.choice(same or [n for _, n in s["dropped"]])
        elif k == "false-elim-minimal":
            self.commands.append("elim.")
            return "_F_"
        self.commands.append(f"{'axiom' if proof else 'moxia'} {name}.")
        return name

    def binder(self, name, s, first_order=False):
        visible = [n for _, n in s["hyps"] + s["ccls"]]
        if first_order:
            kinds = ["variable-reused"]
        else:
            kinds = ["binder-declared", "binder-reuses-hypothesis" if s["hyps"] else None,
                     "binder-reuses-conclusion" if s["ccls"] else None]
        k = self.opportunity(kinds)
        if k == "binder-declared":
            return self.mrng.choice(sorted(self.declared - {"N", "M"}))
        if k == "binder-reuses-hypothesis":
            return self.mrng.choice([n for _, n in s["hyps"]])
        if k == "binder-reuses-conclusion":
            return self.mrng.choice([n for _, n in s["ccls"]])
        if k == "variable-reused":
            pool = visible + [v for v, _ in s["xi"]] + ["c", "d", "f", "P", "A"]
            return self.mrng.choice(pool)
        return name

    def eigen(self, s, body, proof):
        taken = {v for v, _ in s["xi"]} | {n for _, n in s["hyps"] + s["ccls"]} | self.declared
        # named like a binder below the next witnessed quantifier: that witness is captured
        later = set()
        if isinstance(body, PQuant) and (body.quantifier == Quantifier.FORALL) != proof:
            later = bound_names(body.body)
        later = sorted(b for b in later if b not in taken)
        if later and self.rng.randrange(3):
            return self.rng.choice(later)
        inner = sorted(b for b in bound_names(body) if b not in taken)
        if inner and self.rng.randrange(2):      # named like a binder of the body: it is renamed
            return self.rng.choice(inner)
        free = [b for b in BOUND if b not in taken]
        if free and self.rng.randrange(5) < 3:
            return self.rng.choice(free)
        return self.fresh("v", s)

    def annotation(self, p):
        """The printed annotation of a binder, changed when the mutation says so."""
        if self.opportunity(["annotation"]) == "annotation":
            others = [a for a in self.atoms + ["true", "false"] if a != str(p)]
            return self.mrng.choice(others)
        return str(p)

    def instance(self, body, x, u, how):
        inst = body.subst(x, u)
        if bound_names(inst) != bound_names(body):     # a binder renamed: u would be captured
            self.capture.add(how)
        return inst

    def witness(self, s, body):
        """A term of sort N; often a variable that a binder of the body would capture."""
        capturable = [v for v, sort in s["xi"] if sort == "N" and v in bound_names(body)]
        if capturable and self.rng.randrange(3):
            u = TSym(self.rng.choice(capturable))
        else:
            u = self.term_of_sort_n(s["xi"])
        if self.opportunity(["witness-other-sort"]) == "witness-other-sort":
            return TSym("m")
        return u

    def child_state(self, s, **kw):
        t = dict(s)
        t.update(kw)
        t["budget"] = max(0, s["budget"] - 1)
        return t

    def build(self, p, proof, s):
        rng = self.rng
        if s["budget"] and rng.randrange(7) == 0:
            return self.cut(p, proof, s)
        visible = s["hyps"] if proof else s["ccls"]
        matches = [n for q, n in visible if str(q) == str(p)]
        if matches and rng.randrange(2):
            return self.leaf(rng.choice(matches), proof, p, s)
        if isinstance(p, (PSym, PTrue, PFalse)):
            name = str(p)
            if ((proof and name == "true") or (not proof and name == "false" and not self.minimal)) and rng.randrange(2):
                self.commands.append("elim.")
                return "_T_" if proof else "_F_"
            return self.leaf((self.axioms if proof else self.denials)[name], proof, p, s)
        if isinstance(p, PApp):
            return self.atom(p, proof, s)
        if isinstance(p, PQuant):
            return self.quantifier(p, proof, s)
        a, op, b = p.left, p.op, p.right
        if (op == BinOp.IMP) == proof:
            n = self.binder(self.fresh("h", s), s)
            left_out = self.opportunity(["binder-left-out" if proof else None]) == "binder-left-out"
            if not left_out:
                self.commands.append(f"elim {n}.")
            ann = self.annotation(a if proof else b)
            if proof:
                child = self.build(b, True, self.child_state(s, hyps=[(a, n)] + s["hyps"]))
            else:
                dropped = s["dropped"] + (s["ccls"] if self.mode == "lj" else [])
                ccls = [(b, n)] + (s["ccls"] if self.mode == "lk" else [])
                child = self.build(a, False, self.child_state(s, ccls=ccls, dropped=dropped))
            return f"({child})" if left_out else f"\\{n}:{ann}.({child})"
        self.commands.append("elim.")
        if proof:     # e*t proves a - b
            left = self.build(b, False, self.child_state(s))
            right = self.build(a, True, self.child_state(s))
        else:         # t*e refutes a -> b
            dropped = s["dropped"] + (s["ccls"] if self.mode == "lj" else [])
            left = self.build(a, True, self.child_state(s, ccls=s["ccls"] if self.mode == "lk" else [], dropped=dropped))
            right = self.build(b, False, self.child_state(s))
        return f"({left})*({right})"

    def cut(self, p, proof, s):
        c = self.prop(2, s["xi"])
        while not isinstance(c, (PBin, PQuant)):      # cut formulas are compound
            c = self.prop(2, s["xi"])
        name = self.binder(self.fresh("k", s), s)
        self.commands.append(f"cut ({c.to_command()}) {name}.")
        ann = self.annotation(p)
        if proof:
            ccls = [(p, name)] + s["ccls"]
            dropped = s["dropped"] + (ccls if self.mode == "lj" else [])
            t = self.build(c, True, self.child_state(s, ccls=ccls if self.mode == "lk" else [], dropped=dropped))
            e = self.build(c, False, self.child_state(s, ccls=ccls))
            return f";:{name}:{ann}.<{t}:{c}:{e}>"
        hyps = [(p, name)] + s["hyps"]
        dropped = s["dropped"] + (s["ccls"] if self.mode == "lj" else [])
        t = self.build(c, True, self.child_state(s, hyps=hyps, ccls=s["ccls"] if self.mode == "lk" else [],
                                                 dropped=dropped))
        e = self.build(c, False, self.child_state(s, hyps=hyps))
        return f";:'{name}:{ann}.<{t}:{c}:{e}>"

    def atom(self, p, proof, s):
        """`P u` or `R u v` closed against its universal axiom."""
        args = []
        head = p
        while isinstance(head, PApp):
            args.append(head.arg)
            head = head.pred
        args.reverse()
        pred = head.name
        axiom = (f"ax_{pred}" if proof else f"nax_{pred}")
        names = ["x", "y"][: len(args)]
        body = PApp(PSym(pred), TSym("x")) if len(args) == 1 else PApp(PApp(PSym("R"), TSym("x")), TSym("y"))
        if not proof:
            body = PBin(body, BinOp.IMP, PFalse())
        ax = body
        for v in reversed(names):
            ax = PQuant(Quantifier.FORALL, (v,), N, ax)
        name = self.fresh("k" if proof else "j", s)
        self.commands.append(f"cut ({ax.to_command()}) {name}.")
        self.commands.append(f"axiom {axiom}.")
        current = ax
        for u in args:
            self.commands.append(f"elim [{u}].")
            current = self.instance(current.body, current.names[0], u, "captured witness")
        if proof:
            self.commands.append(f"moxia {name}.")
            ctx = "*".join(str(u) if " " not in str(u) else str(u) for u in args) + f"*{name}"
            return f";:{name}:{p}.<{axiom}:{ax}:{ctx}>"
        self.commands += ["elim.", f"axiom {name}.", "elim."]
        ctx = "*".join(str(u) for u in args) + f"*{name}*_F_"
        return f";:'{name}:{p}.<{axiom}:{ax}:{ctx}>"

    def quantifier(self, p, proof, s):
        x, body = p.names[0], p.body
        forall = p.quantifier == Quantifier.FORALL
        if forall == proof:     # introduce a variable: right forall, left exists
            v = self.binder(self.eigen(s, body, proof), s, first_order=True)
            self.commands.append(f"elim {v}.")
            inst = self.instance(body, x, TSym(v), "eigenvariable")
            child = self.build(inst, proof, self.child_state(s, xi=[(v, "N")] + s["xi"]))
            return f"\\{v}:N.({child})" if proof else f"({v}:N).({child})"
        u = self.witness(s, body)
        self.commands.append(f"elim [{u}].")
        inst = self.instance(body, x, u, "captured witness") if str(u) != "m" else body
        child = self.build(inst, proof, self.child_state(s))
        return f"({u},{child})" if proof else f"{u}*({child})"

    def specimen(self):
        if self.fo and self.rng.randrange(3) == 0:
            p = self.capture_shape()
        else:
            p = self.prop(self.rng.randint(1, 4), [])
        proof = self.rng.choice((True, False))
        s = {"hyps": [], "ccls": [], "dropped": [], "xi": [], "budget": 3}
        body = self.build(p, proof, s)
        statement = f"{'theorem' if proof else 'antitheorem'} sample : ({p.to_command()})."
        logic = f"{self.mode} {'minimal' if self.minimal else 'full'}"
        script = "\n".join([f"{self.mode}.", "minimal." if self.minimal else "full.", *self.env, statement,
                            *self.commands, "qed."]) + "\n"
        cert = "\n".join(["aida-certificate 1", "id gen", f"logic {logic}", *self.env, f"statement {statement}",
                          f"side {'proof' if proof else 'refutation'}", f"term {body}"]) + "\n"
        return script, cert


def make(seed: int):
    first = Gen(seed)
    first.specimen()
    mutation = None
    if seed % 2 and first.opportunities:
        # the kind first, then a place where it fits: rare kinds are tried as often as leaves
        pick = random.Random(seed * 31 + 7)
        kind = pick.choice(sorted({k for _, kinds in first.opportunities for k in kinds}))
        index = pick.choice([i for i, kinds in first.opportunities if kind in kinds])
        mutation = (index, kind)
    g = Gen(seed, mutation)
    script, cert = g.specimen()
    family = ("first-order" if g.fo else "propositional") + "".join(f", {c}" for c in sorted(g.capture))
    return script, cert, g.applied or "none", family


def compare(seed, fsp, kernel, failures):
    script, cert, kind, family = make(seed)
    states = payloads(script, fsp)
    errors = [msg for state in states for msg in state.get("errors", [])]
    if errors:
        reference_verdict = "refused " + code_of(errors[0])
    elif states and any("sample defined." in msg for msg in states[-1].get("notes", [])):
        reference_verdict = "accepted strict"
    else:
        reference_verdict = "incomplete"
    if kind == "annotation":
        expect = "refused AnnotationMismatch" if reference_verdict == "accepted strict" else None
    elif kind == "binder-left-out":
        # the term is ill-formed whatever the steps do; Fellowship's answer is reported
        expect = "refused ?"
    else:
        expect = reference_verdict if reference_verdict != "incomplete" else None
    if expect is None:
        failures.mkdir(parents=True, exist_ok=True)
        (failures / f"{seed}.fsp").write_text(script)
        return family, kind, f"generator: Fellowship {reference_verdict}", f"seed {seed}: Fellowship {reference_verdict}"
    cert += f"verdict {expect}\n"
    with tempfile.TemporaryDirectory() as work:
        path = Path(work) / "input.cert"
        path.write_text(cert)
        result = subprocess.run([kernel, "check", str(path)], capture_output=True, text=True, timeout=60)
    if result.returncode:
        failures.mkdir(parents=True, exist_ok=True)
        (failures / f"{seed}.fsp").write_text(script)
        (failures / f"{seed}.cert").write_text(cert)
        return family, kind, "DISAGREEMENT", f"seed {seed} ({family}, {kind}): {result.stderr.strip()[:300]}"
    if expect == "refused ?":
        # the kernel's own code (`check` prints `FILE: refused CODE at PATH`)
        words = result.stdout.split(": ", 1)[-1].split()
        code = words[1] if len(words) > 1 and words[0] == "refused" else "?"
        return family, kind, f"kernel refused {code}; Fellowship {reference_verdict}", None
    return family, kind, expect, None


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("kernel", type=Path)
    ap.add_argument("--count", type=int, default=20000)
    ap.add_argument("--start", type=int, default=0)
    ap.add_argument("--jobs", type=int, default=4)
    ap.add_argument("--failures", type=Path, required=True)
    reference.add_argument(ap)
    args = ap.parse_args(argv)
    fsp, digest, pinned = reference.resolve(args.fsp)
    kernel = args.kernel.resolve()
    print(reference.describe(fsp, digest, pinned), flush=True)
    print(f"kernel {kernel} SHA-256 {hashlib.sha256(kernel.read_bytes()).hexdigest()}", flush=True)
    counts = collections.Counter()
    problems = []
    with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
        seeds = range(args.start, args.start + args.count)
        for family, kind, verdict, problem in pool.map(lambda s: compare(s, fsp, kernel, args.failures), seeds):
            counts[(family, kind, verdict)] += 1
            if problem:
                problems.append(problem)
                print(problem, flush=True)
    by_kind = collections.Counter()
    for (family, kind, verdict), n in counts.items():
        by_kind[(kind, verdict)] += n
    print("\n| family | mutation | verdict | seeds |\n|---|---|---|---|")
    for (family, kind, verdict), n in sorted(counts.items()):
        print(f"| {family} | {kind} | {verdict} | {n} |")
    print("\n| mutation | verdict | seeds |\n|---|---|---|")
    for (kind, verdict), n in sorted(by_kind.items()):
        print(f"| {kind} | {verdict} | {n} |")
    disagreements = sum(n for (f, k, v), n in counts.items() if v == "DISAGREEMENT")
    generator = sum(n for (f, k, v), n in counts.items() if v.startswith("generator"))
    print(f"\n{sum(counts.values())} seeds; {disagreements} disagreement(s); {generator} generator fault(s)")
    return 1 if disagreements or generator else 0


if __name__ == "__main__":
    sys.exit(main())
