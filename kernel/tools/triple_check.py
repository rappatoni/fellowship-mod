"""Triple verification of the corpus (kernel/PLAN.md §6.8, M4): every accepted certificate
checked again by Fellowship and Rocq, and by Vampire, on its closing.

    triple_check.py KERNEL_BIN CORPUS OUT [--jobs N] [--limit N] [--vampire-time S]

For each certificate of CORPUS/certs whose kernel verdict is an acceptance (not marked
outside the fragment, not a divergence the kernel refuses):

1. close it (`aida-kernel close --recorded`, close.rs: sites become axioms of their
   sequents, denials axioms of their negation, referents constants, a refutation of P a
   proof of P -> false) and check the closed certificate with the kernel: it must be
   accepted strict, else "closing failed" (inconclusive);
2. Rocq: Fellowship (the pinned build with the exporter fixes of plan item 12) replays the
   closed term (`aida-kernel steps`, compile mode), `qed.`, `checkout proof term coq.`, and
   `rocq compile` checks the file.  Fellowship refusing the closed term is a contradiction
   with the kernel; Rocq refusing the file is "export or Fellowship suspect", unless its
   error is a known class the exporter does not support (listed in the report);
3. Vampire: the closed statement as a TPTP problem (`aida-kernel tptp`).  First the axioms
   alone: refutable means "no information (axioms contradict)" (G0 amendment 1).  Then the
   conjecture: Theorem confirms, CounterSatisfiable contradicts, anything else is
   inconclusive; "not first-order" is skipped.  In lj and minimal logic a classical proof
   is only a necessary condition, and a certificate closed in full logic (a minimal one
   whose closing uses ex falso) is a weaker check: the table says which.

Writes OUT/results.jsonl (one line per certificate) and OUT/REPORT.org (the tables), and
keeps in OUT/work/<id>/ the closed certificate, script, export and problems of every
certificate that is not confirmed by all three.
AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import argparse
import collections
import concurrent.futures
import json
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
import reference  # noqa: E402

FSP_ERROR = re.compile(r"(?m)^\s*> (?!.*(defined|EOF|Firing))(.*(not trivial|neither in your|Parse error|"
                       r"Name_clash|already defined|undefined|Cowardly|Nothing to|You need|Where is|Tut tut)).*$")


def run(cmd, cwd=None, env=None, timeout=120):
    try:
        p = subprocess.run(cmd, cwd=cwd, env=env, capture_output=True, text=True, timeout=timeout)
        return p.returncode, p.stdout + p.stderr
    except subprocess.TimeoutExpired:
        return None, "timeout"


def szs(output: str) -> str:
    m = re.search(r"SZS status (\w+)", output)
    return m.group(1) if m else "no status"


def rocq_class(output: str) -> str:
    lines = [ln.strip() for ln in output.splitlines() if ln.strip().startswith("Error")]
    if not lines:
        return "error (no message)"
    rest = output[output.find(lines[0]):].splitlines()
    text = " ".join(x.strip() for x in rest[:4])
    text = re.sub(r'"([^"]{13,})"', '"…"', text)
    return text[:160]


#: Rocq's bidirectionality hint for ex_intro: the predicate is taken from the expected type
#: before the arguments are typed.  Not part of the exporter (plan item 12 allows three fixes
#: only); the driver tries it on a refused file and reports the result apart, for the author.
EX_INTRO_HINT = "Arguments ex_intro _ _ & _ _."


def export_class(cert_text: str, closed_text: str, error: str):
    """The known reason an export is refused, or None (SPEC/DIVERGENCES, G0 review 5.1)."""
    if re.search(r"(?m)^declare _ ", closed_text):
        return "export not supported: _ declared as a symbol (D-06)"
    if "which should be Set, Prop or Type" in error:
        return "export not supported: a constant used as a sort (D-05)"
    if re.search(r'In environment\s+(\w+) : \w+\s+The term "\1" has type', error):
        return "export not supported: a variable named like an axiom (D-17)"
    props = " ".join(ln for ln in closed_text.splitlines() if ln.startswith(("declare", "statement", "term ")))
    if re.search(r"(?<![<-])-(?!>)", props.replace("->", "")):
        return "export not supported: subtraction (G0 review 5.1)"
    return None


def selected(cert_text: str) -> bool:
    lines = cert_text.splitlines()
    verdict = next((ln[8:] for ln in lines if ln.startswith("verdict ")), "")
    if not verdict.startswith("accepted"):
        return False
    if any(ln.startswith("fragment ") for ln in lines):
        return False
    # a divergence where the kernel refuses carries its own verdict; goals-only ones are kept
    return not any(ln.startswith("term-verdict refused") for ln in lines)


def check_one(binary: str, fsp: str, cert: Path, work: Path, vampire_time: int) -> dict:
    text = cert.read_text()
    lines = text.splitlines()
    logic = next((ln[6:] for ln in lines if ln.startswith("logic ")), "")
    sites = sum(1 for ln in lines if ln.startswith("site "))
    side = next((ln[5:] for ln in lines if ln.startswith("side ")), "")
    result = {"id": cert.stem, "logic": logic, "side": side, "sites": sites,
              "first_order": any(re.search(r"\b(forall|exists)\b", ln) or "[" in ln
                                 for ln in lines if ln.startswith(("statement ", "declare ")))}
    d = (work / cert.stem).resolve()          # absolute: Fellowship runs in d and writes to -o
    d.mkdir(parents=True, exist_ok=True)
    code, out = run([binary, "close", "--recorded", str(cert)])
    if code != 0:
        return dict(result, closing="failed", closing_error=out.strip()[-200:])
    if "statement " in out and re.search(r"(?m)^statement .*forall \w+(,\w+)*:bool", text):
        result["bool_quantifier"] = True
    closed = d / "closed.cert"
    closed.write_text(out)
    result["weakened"] = "# closed in full logic" in out
    code, out = run([binary, "check", str(closed)])
    if code != 0 or "accepted strict" not in out:
        reason = ("refused by the kernel: a quantifier over bool left a symbol unbound (D-07, G2 notice)"
                  if result.get("bool_quantifier") else "refused by the kernel")
        return dict(result, closing=reason, closing_error=out.strip()[-200:])
    result["closing"] = "ok"
    # Rocq
    code, steps = run([binary, "steps", str(closed)])
    if code != 0:
        result["rocq"] = "no steps"
        result["rocq_error"] = steps.strip()[-200:]
    else:
        (d / "closed.fsp").write_text(steps + "checkout proof term coq.\n")
        env = dict(os.environ, FSP_MACHINE="0", FSP_EXPORT_BATCH="1")
        v = d / "closed.v"
        v.unlink(missing_ok=True)
        code, out = run([fsp, "-ascii", "-o", str(d / "closed"), "-c", "closed.fsp"], cwd=d, env=env)
        # Fellowship's verdict is its own: the closed theorem is "defined" or it is not (the
        # exit status also reflects the export, G3 review condition 3)
        name = re.search(r"(?m)^statement theorem (\w+)", (d / "closed.cert").read_text())
        accepted = bool(name) and re.search(rf"\b{re.escape(name.group(1))} defined\b", out or "")
        if not accepted:
            message = FSP_ERROR.search(out)
            divergence = next((ln.split()[1] for ln in lines if ln.startswith("divergence ")), None)
            result["rocq"] = (f"Fellowship refuses the closed term: listed divergence {divergence}" if divergence else
                              "Fellowship refuses the closed term")
            result["rocq_error"] = (message.group(2) if message else out.strip()[-200:])[:200]
        elif not v.exists():
            result["rocq"] = "no file exported (Fellowship accepted the closed term)"
            result["rocq_error"] = f"exit {code}; " + out.strip()[-160:]
        else:
            code, out = run(["rocq", "compile", v.name], cwd=d, timeout=300)
            if code == 0:
                result["rocq"] = "confirmed"
            else:
                error = rocq_class(out) if code is not None else "timeout"
                result["rocq_error"] = error
                lines_v = v.read_text().splitlines()
                hinted = d / "closed_hint.v"
                hinted.write_text("\n".join(lines_v[:1] + [EX_INTRO_HINT] + lines_v[1:]) + "\n")
                hint_code, _ = run(["rocq", "compile", hinted.name], cwd=d, timeout=300)
                if hint_code == 0:
                    result["rocq"] = "confirmed with the ex_intro hint only"
                else:
                    known = export_class(text, (d / "closed.cert").read_text(), out)
                    result["rocq"] = known or "Rocq refuses the export (export or Fellowship suspect)"
    # Vampire
    code, problem = run([binary, "tptp", str(closed)])
    if code != 0:
        if "not first-order" in problem:
            result["vampire"] = "not first-order"
        else:
            result["vampire"] = "no problem written"
            result["vampire_error"] = problem.strip()[-200:]
        return result
    (d / "closed.p").write_text(problem)
    _, axioms = run([binary, "tptp", "--axioms-only", str(closed)])
    (d / "axioms.p").write_text(axioms)
    _, out = run(["vampire", "--mode", "casc", "-t", str(vampire_time), str(d / "axioms.p")],
                 timeout=vampire_time + 30)
    if szs(out) == "Unsatisfiable":
        result["vampire"] = contradiction_source(d, vampire_time)
        return result
    _, out = run(["vampire", "--mode", "casc", "-t", str(vampire_time), str(d / "closed.p")],
                 timeout=vampire_time + 30)
    status = szs(out)
    result["vampire"] = {"Theorem": "confirmed", "CounterSatisfiable": "counter-model"}.get(status, f"inconclusive ({status})")
    return result


def contradiction_source(d: Path, vampire_time: int) -> str:
    """Which axioms contradict: the certificate's own (declared axioms and denials), or
    only together with the axioms the closing made of its open sites."""
    own = [ln for ln in (d / "axioms.p").read_text().splitlines() if not ln.startswith("tff(ax_site_")]
    (d / "own-axioms.p").write_text("\n".join(own) + "\n")
    _, out = run(["vampire", "--mode", "casc", "-t", str(vampire_time), str(d / "own-axioms.p")],
                 timeout=vampire_time + 30)
    if szs(out) == "Unsatisfiable":
        return "no information: the certificate's axioms and denials contradict"
    return "no information: they contradict with the site axioms"


def report(results: list, out: Path, fsp_line: str, kernel_hash: str):
    def table(rows, header):
        widths = [max(len(str(r[i])) for r in [header] + rows) for i in range(len(header))]
        line = lambda r: "| " + " | ".join(str(c).ljust(w) for c, w in zip(r, widths)) + " |"
        return "\n".join([line(header), "|" + "|".join("-" * (w + 2) for w in widths) + "|"] + [line(r) for r in rows])

    lines = ["#+title: Triple verification of the corpus (M4)", "",
             "AI-generated by kernel/tools/triple_check.py.", "", f"- {fsp_line}", f"- aida-kernel SHA-256 {kernel_hash}",
             f"- {len(results)} accepted certificates", ""]
    keys = [("closing", "closing"), ("rocq", "Rocq"), ("vampire", "Vampire")]
    for key, title in keys:
        c = collections.Counter(r.get(key, "—") for r in results)
        lines += [f"* {title}", "", table(sorted(c.items(), key=lambda x: -x[1]), ["outcome", "certificates"]), ""]
    cross = collections.Counter((r.get("rocq", "—"), r.get("vampire", "—")) for r in results
                                if r.get("rocq") != "confirmed")
    lines += ["* Vampire where Rocq did not confirm", "",
              table([[a, b, n] for (a, b), n in sorted(cross.items())], ["Rocq", "Vampire", "certificates"]), ""]
    by = collections.Counter((r["logic"], r["side"], "sites" if r["sites"] else "closed",
                              "first-order" if r.get("first_order") else "propositional",
                              r.get("rocq", "—"), r.get("vampire", "—")) for r in results)
    lines += ["* By stratum", "", table([list(k) + [n] for k, n in sorted(by.items())],
                                         ["logic", "side", "sites", "fragment", "Rocq", "Vampire", "certificates"]), ""]
    errors = collections.Counter(r.get("rocq_error", "") for r in results if r.get("rocq") not in ("confirmed", None))
    if errors:
        lines += ["* Rocq and Fellowship errors (first error, class)", "",
                  table([[e, n] for e, n in errors.most_common()], ["error", "certificates"]), ""]
    examples = {}
    for r in results:
        for key in ("closing", "rocq", "vampire"):
            v = r.get(key)
            if v and v not in ("ok", "confirmed"):
                examples.setdefault((key, v), r["id"])
    if examples:
        lines += ["* One certificate per outcome that is not a confirmation", "",
                  table([[k, v, i] for (k, v), i in sorted(examples.items())], ["check", "outcome", "certificate"]), ""]
    (out / "REPORT.org").write_text("\n".join(lines) + "\n")


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("binary")
    ap.add_argument("corpus", type=Path)
    ap.add_argument("out", type=Path)
    ap.add_argument("--jobs", type=int, default=2)
    ap.add_argument("--limit", type=int, default=0)
    ap.add_argument("--vampire-time", type=int, default=10)
    ap.add_argument("--reclassify", action="store_true",
                    help="split the contradicting axioms of an earlier run in OUT by source, from OUT/work")
    reference.add_argument(ap)
    args = ap.parse_args(argv)
    args.out = args.out.resolve()            # G3 review, condition 3
    args.corpus = args.corpus.resolve()
    path, digest, is_ref = reference.resolve(args.fsp)
    fsp_line = reference.describe(path, digest, is_ref)
    print(fsp_line, flush=True)
    import hashlib
    kernel_hash = hashlib.sha256(Path(args.binary).read_bytes()).hexdigest()
    if args.reclassify:
        results = [json.loads(ln) for ln in (args.out / "results.jsonl").read_text().splitlines() if ln]
        todo = [r for r in results if str(r.get("vampire", "")).startswith("no information")]
        with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
            for r, v in zip(todo, pool.map(lambda r: contradiction_source(args.out / "work" / r["id"],
                                                                          args.vampire_time), todo)):
                r["vampire"] = v
        (args.out / "results.jsonl").write_text("".join(json.dumps(r) + "\n" for r in results))
        report(results, args.out, fsp_line, kernel_hash)
        print(dict(collections.Counter(r.get("vampire", "—") for r in results)))
        return 0
    certs = [c for c in sorted((args.corpus / "certs").glob("*.cert")) if selected(c.read_text())]
    if args.limit:
        certs = certs[: args.limit]
    args.out.mkdir(parents=True, exist_ok=True)
    results = []
    work = args.out / "work"                 # the files of every certificate not confirmed by all
    shutil.rmtree(work, ignore_errors=True)
    with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool, \
            (args.out / "results.jsonl").open("w") as log:
        futures = [pool.submit(check_one, str(Path(args.binary).resolve()), str(path), c, work,
                               args.vampire_time) for c in certs]
        for i, f in enumerate(concurrent.futures.as_completed(futures), 1):
            r = f.result()
            if r.get("closing") == "ok" and r.get("rocq") == "confirmed" and r.get("vampire") == "confirmed":
                shutil.rmtree(work / r["id"], ignore_errors=True)
            results.append(r)
            log.write(json.dumps(r) + "\n")
            if i % 200 == 0:
                print(f"{i} of {len(certs)}", flush=True)
    report(results, args.out, fsp_line, kernel_hash)
    counts = {k: collections.Counter(r.get(k, "—") for r in results) for k in ("closing", "rocq", "vampire")}
    print(f"{len(results)} certificates: " + "; ".join(f"{k} {dict(v)}" for k, v in counts.items()))
    return 0


if __name__ == "__main__":
    sys.exit(main())
