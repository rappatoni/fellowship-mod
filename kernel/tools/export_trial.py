#!/usr/bin/env python3
"""The export trial of gate G0 (kernel/PLAN.md, M0 and section 7).

    kernel/tools/export_trial.py CORPUS_DIR OUT_DIR [--count 200] [--seed 1]
    kernel/tools/export_trial.py CORPUS_DIR OUT_DIR --ids EARLIER/results.jsonl   # M4

Takes accepted attempts of the corpus (build_corpus.py's output), stratified
by side, sites, linearity and fragment, and runs the Rocq check of PLAN
section 7 on each, with Fellowship's exporter as it is plus the batch-output
patch (FSP_EXPORT_BATCH=1):

1. a fresh fsp (``-o`` a scratch prefix), the logic, the environment;
2. closing, in this driver only (a prototype of wrap/audit/close.py): every
   open site becomes a fresh declared axiom stating its sequent - visible
   hypotheses as premises, first-order variables universally quantified, a
   refutation site as a premise implying ``false`` - applied where the site
   was; discourse referents become declared constants; a refutation of P
   becomes a proof of ``P -> false``.  This rewriting is how the audit hands
   a term to Rocq; it is not how AIDA represents a site or a refutation;
3. the closed term replayed through the wrapper's instruction generator,
   ``qed.``, ``checkout proof term coq.``;
4. ``rocq compile`` on the file as written, and on the file with one
   candidate header fix (``Implicit Arguments classic [P].`` replaced by
   ``Arguments classic {P}.``) to inform G0's decision on exporter fixes.

Writes OUT_DIR/results.jsonl (one line per certificate with the stage it
reached and the first error) and OUT_DIR/REPORT.org (the tables).
"""
import argparse
import collections
import json
import os
import random
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))

import logging  # noqa: E402
logging.disable(logging.WARNING)

from core.ac.ast import ID, DI, Mu, Mutilde, Lamda, Hyp  # noqa: E402

sys.path.insert(0, str(Path(__file__).resolve().parent))
from build_corpus import goals_of  # noqa: E402
import reference  # noqa: E402

FSP = reference.FSP
_REFERENT = re.compile(r"(?<![\w'])([?!])([A-Za-z_][A-Za-z0-9_']*)")
# A site may follow a binder's dot (`\\x:A.?1.1`); a context site's number
# must not start inside another number (`1.1.2?`).
_TERM_SITE = re.compile(r"(?<![\w])([?!])(\d+(?:\.\d+)*)")
_CONTEXT_SITE = re.compile(r"(?<![\w?!])(?<!\d\.)(\d+(?:\.\d+)*)([?!])(?![\w])")
_STATEMENT = re.compile(r"^\s*(anti)?theorem\s+(\S+?)\s*:\s*(\[[^\]]*\]\s*)?(.*?)\s*\.\s*$", re.S)


def referent_name(sigil: str, name: str) -> str:
    return f"ref_{'q' if sigil == '?' else 'b'}_{name}"


def rename_referents(text: str) -> str:
    return _REFERENT.sub(lambda m: referent_name(m.group(1), m.group(2)), text)


def site_name(number: str) -> str:
    return "site_" + number.replace(".", "_")


def goal_fields(goal):
    out = {}
    for item in goal[1:]:
        if isinstance(item, list) and item:
            out[item[0]] = item[1:] if item[0] in ("hyps", "ccls", "env") else (item[1] if len(item) > 1 else None)
    return out


def kv(entry):
    return {e[0]: e[1] for e in entry if isinstance(e, list) and len(e) == 2}


def walk(node, seen=None):
    """Every proof-term node under ``node`` (attributes searched generically)."""
    stack = [node]
    while stack:
        n = stack.pop()
        yield n
        for v in vars(n).values() if hasattr(n, "__dict__") else ():
            if hasattr(v, "__dict__") and type(v).__module__.startswith("core.ac"):
                stack.append(v)


def non_linear(term) -> bool:
    """A continuation bound by a mu that occurs more than once: what
    Fellowship's export rewrites with excluded middle."""
    for n in walk(term):
        if isinstance(n, Mu):
            name = n.id.name
            uses = sum(1 for m in walk(n.term) if isinstance(m, ID) and m.name == name)
            uses += sum(1 for m in walk(n.context) if isinstance(m, ID) and m.name == name)
            if uses > 1:
                return True
    return False


def parse_term(text: str, declarations):
    from core.ac.syntax import parse_proof_term
    from core.ac.resolve import resolve
    from core.dc.argument import Argument
    unicode = Argument._normalize_pt_to_unicode(text)
    return resolve(parse_proof_term(unicode), declarations)


def closing(term_text: str, goals, minimal: bool):
    """The closed term's text and the axioms to declare first."""
    by_meta = {}
    for g in goals:
        f = goal_fields(g)
        by_meta[f.get("meta")] = f
    axioms, problems = [], []

    def sequent(meta):
        f = by_meta.get(meta)
        if f is None:
            problems.append(f"no goal for site {meta}")
            return None
        hyps = [kv(h) for h in f.get("hyps") or []]
        hyps = [(h["name"], rename_referents(h["prop"])) for h in hyps if h.get("visible") == "t"]
        variables = [(e["name"], e["sort"]) for e in (kv(x) for x in f.get("env") or [])
                     if not e["name"].startswith(("?", "!"))]
        return f.get("side"), rename_referents(f.get("active-prop")), hyps, variables

    def premises(hyps, conclusion, variables):
        # Fellowship prints an application as `P x` and reads only `P[x]`:
        # what goes into a command is rendered for its parser
        from core.ac.prop_render import prop_to_command
        prop = prop_to_command(conclusion)
        for _, h in reversed(hyps):
            prop = f"({prop_to_command(h)}) -> ({prop})"
        for v, s in reversed(variables):
            prop = f"forall {v}:{s}, ({prop})"
        return prop

    def apply(variables, hyps, tail):
        context = tail
        for name, _ in reversed(hyps):
            context = f"{name}*{context}"
        for v, _ in reversed(variables):
            context = f"{v}*{context}"
        return context

    def term_site(match):
        meta = match.group(2)
        s = sequent(meta)
        if s is None:
            return match.group(0)
        side, prop, hyps, variables = s
        name, k = site_name(meta), "k_" + site_name(meta)
        axioms.append(f"declare {name} : ({premises(hyps, prop, variables)}).")
        return f";:{k}:({prop}).<{name}||{apply(variables, hyps, k)}>"

    def context_site(match):
        meta = match.group(1)
        s = sequent(meta)
        if s is None:
            return match.group(0)
        side, prop, hyps, variables = s
        if minimal:
            problems.append("refutation site in minimal logic (no _F_ to close it with)")
        name, x = site_name(meta), "x_" + site_name(meta)
        axioms.append(f"declare {name} : ({premises(hyps + [(x, prop)], 'false', variables)}).")
        return f";:'{x}:({prop}).<{name}||{apply(variables, hyps + [(x, prop)], '_F_')}>"

    text = _CONTEXT_SITE.sub(context_site, term_text)
    text = _TERM_SITE.sub(term_site, text)
    return text, axioms, problems


def classify_rocq(output: str) -> str:
    """Rocq's first error as a class: names and long types replaced, the
    expected type kept when short (``False`` tells a refutation apart)."""
    lines = [l.strip() for l in output.splitlines() if l.strip()]
    lines = [l for l in lines if not l.startswith(("File ", "Warning", "[", "Use \"From", "or the deprecated",
                                                   "for compatibility"))]
    try:
        i = next(i for i, l in enumerate(lines) if l.startswith("Error"))
    except StopIteration:
        return "error (no message)"
    rest = lines[i:]
    head = rest[0][len("Error:"):].strip()
    body = rest[1:]
    if head in ("", "In environment") or head.startswith("In environment"):
        # the environment's entries (wrapped over several lines when long)
        # come first; the message starts at its first sentence
        starts = [i for i, l in enumerate(body)
                  if re.match(r"^(The |Unable|Illegal|Found|Cannot|Unbound|No |Incorrect|Ill-typed)", l)]
        head = " ".join(body[starts[0]:] if starts else body[-2:])
    else:
        head = " ".join([head] + body[:1])
    def short(m):
        text = m.group(1)
        return f'"{text}"' if len(text) <= 12 else '"…"'
    head = re.sub(r'"([^"]*)"', short, head)
    return head[:150]


def run_one(entry, corpus: Path, work: Path, rocq: str) -> dict:
    from wrap.prover import ProverWrapper, ProverError
    from core.comp.enrich import PropEnrichmentVisitor
    from core.ac.instructions import InstructionsGenerationVisitor
    cid = entry["id"]
    lines = (corpus / "traces" / f"{cid}.jsonl").read_text(encoding="utf-8").splitlines()
    header, final = json.loads(lines[0]), json.loads(lines[-1])["final"] or {}
    result = {"id": cid, "side": entry["side"], "logic": entry["logic"], "minimal": entry["minimal"],
              "fragment": entry["fragment"], "referents": entry["referents"],
              "sites": entry["obligations"] + entry["delegations"], "outcome": entry["outcome"]}
    term_text = final.get("proof-term")
    if not term_text:
        return dict(result, stage="no-term", error="the attempt's final term was not recorded")
    match = _STATEMENT.match(header["statement"])
    if not match:
        return dict(result, stage="statement", error=f"unread statement {header['statement']!r}")
    anti, name, _refs, prop = match.groups()
    prop = rename_referents(prop)
    directory = work / cid
    shutil.rmtree(directory, ignore_errors=True)
    directory.mkdir(parents=True)
    prefix = directory / "cert"
    env = dict(os.environ, FSP_MACHINE="1", FSP_EXPORT_BATCH="1", ACDC_GRACE="60")
    session = ProverWrapper(f"{FSP} -o {prefix}", env=env)
    stage = "environment"
    try:
        session.new_document("lj" if header["logic"]["lj"] else "lk", header["logic"]["minimal"])
        for line in header["env"]:
            session.send_command(rename_referents(line))
        opened = goals_of(header.get("opened"))
        for e in (kv(x) for x in (goal_fields(opened[0]).get("env") or [] if opened else [])):
            # a discourse referent becomes a declared constant of its sort
            if e["name"].startswith(("?", "!")):
                session.send_command(f"declare {referent_name(e['name'][0], e['name'][1:])} : {e['sort']}.")
        stage = "closing"
        text = rename_referents(term_text)
        closed, axioms, problems = closing(text, goals_of(final), header["logic"]["minimal"])
        if problems:
            return dict(result, stage="closing", error="; ".join(sorted(set(problems))))
        for axiom in axioms:
            session.send_command(axiom)
        body = parse_term(closed, session.declarations)
        result["non_linear"] = non_linear(body)
        statement = prop
        if anti:
            # a refutation of P exported as a proof of P -> false
            if not isinstance(body, Mutilde):
                return dict(result, stage="closing", error="refutation term not rooted in mu'")
            body = Lamda(Hyp(DI(body.di.name), body.prop), Mu(ID("k_refutation"), "false", body.term, body.context))
            statement = f"(({prop[1:-1] if prop.startswith('(') and prop.endswith(')') else prop}) -> false)"
        stage = "instructions"
        body = PropEnrichmentVisitor(axiom_props=session.declarations).visit(body)
        instructions = list(InstructionsGenerationVisitor().return_instructions(body))
        stage = "replay"
        session.send_command(f"theorem {name}_export : {statement if statement.startswith('(') else '(' + statement + ')'}.")
        for instruction in instructions:
            session.send_command(instruction if instruction.endswith(".") else instruction + ".")
        stage = "qed"
        session.send_command("qed.")
        stage = "export"
        session.send_command("checkout proof term coq.")
    except ProverError as e:
        return dict(result, stage=stage, error=str(e)[:200])
    except Exception as e:                            # a fault of this driver or the generator
        return dict(result, stage=stage, error=f"{type(e).__name__}: {e}"[:200])
    finally:
        try:
            session.close()
        except Exception:
            pass
    v = Path(f"{prefix}.v")
    if not v.exists():
        return dict(result, stage="export", error="no .v file written")
    outcomes = {}
    for label, source in (("as-is", v.read_text()),
                          ("header-fix", v.read_text().replace("Implicit Arguments classic [P].",
                                                               "Arguments classic {P}."))):
        path = directory / f"cert_{label.replace('-', '_')}.v"
        path.write_text(source)
        done = subprocess.run([rocq, "compile", path.name], cwd=directory, capture_output=True,
                              text=True, timeout=120)
        outcomes[label] = "compiles" if done.returncode == 0 else classify_rocq(done.stderr + done.stdout)
    return dict(result, stage="rocq", rocq_as_is=outcomes["as-is"], rocq_header_fix=outcomes["header-fix"])


def linearity(corpus: Path, cid: str):
    """Whether the attempt's final term is non-linear (None if it cannot be
    read or is too large to read quickly)."""
    lines = (corpus / "traces" / f"{cid}.jsonl").read_text(encoding="utf-8").splitlines()
    term = (json.loads(lines[-1])["final"] or {}).get("proof-term")
    if not term or len(term) > 6000:
        return None
    try:
        from core.ac.syntax import parse_proof_term
        from core.dc.argument import Argument
        return non_linear(parse_proof_term(Argument._normalize_pt_to_unicode(term)))
    except Exception:
        return None


def select(index, count, seed, corpus: Path):
    """``count`` accepted attempts, round robin over the strata side x sites
    x linearity x fragment x logic, each stratum in a seeded random order."""
    rng = random.Random(seed)
    accepted = [e for e in index if e["outcome"] in ("accepted", "proved")]
    strata = collections.defaultdict(list)
    for e in accepted:
        e["non_linear"] = linearity(corpus, e["id"])
        if e["non_linear"] is None:
            continue
        strata[(e["side"], e["obligations"] + e["delegations"] > 0, e["non_linear"], e["fragment"],
                e["logic"], e["minimal"])].append(e)
    for group in strata.values():
        rng.shuffle(group)
    chosen = []
    queues = [collections.deque(g) for _, g in sorted(strata.items(), key=str)]
    while len(chosen) < count and any(queues):
        for q in queues:
            if q and len(chosen) < count:
                chosen.append(q.popleft())
    return chosen


def report(results, out: Path):
    def table(title, rows, header):
        lines = [f"** {title}", "", "| " + " | ".join(header) + " |",
                 "|" + "|".join("-" * (len(h) + 2) for h in header) + "|"]
        lines += ["| " + " | ".join(str(c) for c in r) + " |" for r in rows]
        return "\n".join(lines) + "\n"
    n = len(results)
    compiled = lambda key: sum(1 for r in results if r.get(key) == "compiles")
    fsp, digest, is_reference = reference.resolve(None if FSP == reference.FSP else FSP)
    parts = ["#+title: Export trial (gate G0)\n\nAI-generated by kernel/tools/export_trial.py; "
             f"{reference.describe(fsp, digest, is_reference)}.\n",
             f"{n} accepted certificates; compile in Rocq as exported: {compiled('rocq_as_is')}; "
             f"with the candidate header fix: {compiled('rocq_header_fix')}.\n"]
    strata = collections.defaultdict(list)
    for r in results:
        strata[(r["side"], "sites" if r["sites"] else "closed", r.get("non_linear", "?"), r["fragment"],
                r["logic"] + (" minimal" if r["minimal"] else ""))].append(r)
    rows = [(*k, len(v), sum(1 for r in v if r.get("rocq_as_is") == "compiles"),
             sum(1 for r in v if r.get("rocq_header_fix") == "compiles")) for k, v in sorted(strata.items(), key=str)]
    parts.append(table("By stratum", rows, ["side", "sites", "non-linear", "fragment", "logic", "certificates",
                                            "compile as is", "compile with header fix"]))
    stages = collections.Counter((r["stage"], r.get("error", "")[:90]) for r in results if r["stage"] != "rocq")
    parts.append(table("Stopped before Rocq (stage, first error)", [(s, e, c) for (s, e), c in stages.most_common()],
                       ["stage", "error", "certificates"]))
    for key, title in (("rocq_as_is", "Rocq errors, file as exported"),
                       ("rocq_header_fix", "Rocq errors, with the header fix")):
        errors = collections.Counter(r[key] for r in results if r.get(key) not in (None, "compiles"))
        parts.append(table(title, errors.most_common(), ["first error", "certificates"]))
    (out / "REPORT.org").write_text("\n".join(parts), encoding="utf-8")


def reclassify(out: Path, work: Path, rocq: str) -> None:
    """Classify the Rocq errors of an earlier run again from its work files."""
    results = [json.loads(l) for l in (out / "results.jsonl").read_text().splitlines() if l]
    for r in results:
        if r.get("stage") != "rocq":
            continue
        for key, name in (("rocq_as_is", "cert_as_is.v"), ("rocq_header_fix", "cert_header_fix.v")):
            if r.get(key) in (None, "compiles"):
                continue
            done = subprocess.run([rocq, "compile", name], cwd=work / r["id"], capture_output=True,
                                  text=True, timeout=120)
            r[key] = "compiles" if done.returncode == 0 else classify_rocq(done.stderr + done.stdout)
    with (out / "results.jsonl").open("w", encoding="utf-8") as f:
        for r in results:
            f.write(json.dumps(r, ensure_ascii=False) + "\n")
    report(results, out)


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("corpus", type=Path)
    ap.add_argument("out", type=Path)
    ap.add_argument("--count", type=int, default=200)
    ap.add_argument("--seed", type=int, default=1)
    ap.add_argument("--rocq", default=shutil.which("rocq") or "rocq")
    ap.add_argument("--ids", type=Path, metavar="RESULTS_JSONL",
                    help="run exactly the certificates of an earlier trial (M4: G0's sample again)")
    ap.add_argument("--reclassify", type=Path, metavar="WORK_DIR",
                    help="classify the Rocq errors of the run in OUT again from its work files")
    reference.add_argument(ap)
    args = ap.parse_args()
    global FSP
    try:
        FSP, digest, is_reference = reference.resolve(args.fsp)
    except reference.NotTheReference as e:
        print(e, file=sys.stderr)
        return 1
    print(reference.describe(FSP, digest, is_reference), flush=True)
    if args.reclassify:
        reclassify(args.out, args.reclassify, args.rocq)
        return 0
    index = [json.loads(l) for l in (args.corpus / "index.jsonl").read_text().splitlines() if l]
    if args.ids:
        wanted = [json.loads(l)["id"] for l in args.ids.read_text().splitlines() if l]
        by_id = {e["id"]: e for e in index}
        missing = [i for i in wanted if i not in by_id]
        if missing:
            print(f"not in the corpus: {', '.join(missing)}", file=sys.stderr)
            return 1
        chosen = [by_id[i] for i in wanted]
        for e in chosen:
            e["non_linear"] = linearity(args.corpus, e["id"])
    else:
        chosen = select(index, args.count, args.seed, args.corpus)
    args.out.mkdir(parents=True, exist_ok=True)
    work = Path(tempfile.mkdtemp(prefix="export-trial-"))
    results = []
    with (args.out / "results.jsonl").open("w", encoding="utf-8") as f:
        for i, entry in enumerate(chosen, 1):
            r = run_one(entry, args.corpus, work, args.rocq)
            results.append(r)
            f.write(json.dumps(r, ensure_ascii=False) + "\n")
            f.flush()
            print(f"{i:4d} {r['id']} {r['stage']:12s} {r.get('rocq_as_is', r.get('error', ''))[:60]!s:60s} "
                  f"{r.get('rocq_header_fix', '')[:40]}", flush=True)
    report(results, args.out)
    print(f"work files in {work}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
