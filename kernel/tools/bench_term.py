"""The benchmark term of PLAN §8 recorded as a corpus attempt: the issue term of the
doubled chain (`bench/perf-2026-11/scripts/replay_scale.py`, k = 9: 44,969 nodes), the term
AIDA's type check sends to Fellowship, replayed with the recorder on.

    ACDC_RECORD=DIR FSP_TYPECHECK=0 FSP_MACHINE=1 bench_term.py [K]
    build_corpus.py DIR OUT
    bench_term.py certificate OUT/traces/<id of typecheck_tc9>.jsonl OUT.cert

The document is replay_scale.py's `doc(k)` (copied: that script runs on import).  The
wrapper builds the issue term with the pinned Fellowship and type-checks it
(`core/dc/typecheck.py`); the recorder keeps the replay's step trace and the term sent, so
the certificate carries Fellowship's term, its open sites and the sent term in the
kernel's syntax, as every corpus certificate does.  The replay is recorded quietly (the
proof term of each of its 31,177 steps is left out: with them the trace would take some
9 GB), so trace_to_cert.py cannot carry the term along the steps; the `certificate` mode
writes it from the trace's last state instead: Fellowship's final term as printed, the
root command given its formula (the statement), the others `<t||e>`, read as `<t::e>`: the
reader infers those cut formulas (SPEC F.1),
Fellowship's open goals as site lines, and the sent term with its formulas.  AI-written (Claude Opus 5.5).
"""

from __future__ import annotations

import logging
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))
sys.path.insert(0, str(Path(__file__).resolve().parent))
logging.disable(logging.WARNING)

import reference  # noqa: E402


def doc(k):
    lines = ["lk.", "declare " + ", ".join(f"P{i}" for i in range(k + 1)) + " : bool."]
    for i in range(1, k + 1):
        for a in range(2):
            lines.append(f"declare r{i}_{a} : (P{i-1} -> P{i}).")
    lines += ["argument a0 : (P0).", "by default.", "dixi."]
    for i in range(1, k + 1):
        for a in range(2):
            lines += [f"argument a{i}_{a} : (P{i}).", f"cut (P{i-1} -> P{i}) th.", f"axiom r{i}_{a}.",
                      "elim.", "next.", "moxia.", "dixi."]   # the refutation goal (D-11)
    return lines


def count(n) -> int:
    seen, stack = 0, [n]
    while stack:
        x = stack.pop()
        seen += 1
        for v in (vars(x).values() if hasattr(x, "__dict__") else []):
            if hasattr(v, "__dict__") and type(v).__module__.startswith("core.ac"):
                stack.append(v)
    return seen


def certificate(trace: Path, out: Path) -> int:
    import json

    import trace_to_cert as ttc
    rows = [json.loads(line) for line in trace.read_text().splitlines()]
    header, steps, final = rows[0], [r for r in rows[1:] if "command" in r], rows[-1]["final"]
    term = final["proof-term"]
    # the root command's formula is the statement (SPEC E.1): Fellowship prints the wrapper
    # ;:thesis:P.<t||thesis>, the kernel verifies it with its formula (SPEC F.5)
    statement = term[len(";:thesis:"):term.index(".<")]
    if not (term.startswith(";:thesis:") and term.endswith("||thesis>")):
        raise SystemExit("not Fellowship's statement wrapper")
    term = term[: -len("||thesis>")] + f":{statement}:thesis>"
    logic = header["logic"]
    lines = ["aida-certificate 1", f"id {header['id']}",
             f"logic {'lj' if logic['lj'] else 'lk'} {'minimal' if logic['minimal'] else 'full'}",
             *header["env"], f"statement {header['statement']}", f"side {header['side']}",
             "term-origin fellowship", f"term {term}", "verdict accepted"]
    sites = ttc.goals(final)
    for g in sites:
        mark = "obligation" if g["kind"] == "goal" else "delegation"
        kind = ttc.term_kind(term, g["meta"], g["side"]) or mark
        lines.append(f"site {g['meta']} {kind} {'right' if g['side'] == 'rhs' else 'left'} : "
                     f"hyps {ttc.sequent(g['hyps'])} ; ccls {ttc.sequent(g['ccls'])} ; "
                     f"vars {ttc.sequent(g['env'])} ; {g['prop']}")
    if header.get("sent"):
        lines += ttc.sent_lines(header["sent"], steps)
    out.write_text("\n".join(lines) + "\n")
    print(f"{out}: {len(term)} characters, {len(sites)} site(s), {len(steps)} step(s) in the trace")
    return 0


def main() -> int:
    import os
    if len(sys.argv) == 4 and sys.argv[1] == "certificate":
        return certificate(Path(sys.argv[2]), Path(sys.argv[3]))
    k = int(sys.argv[1]) if len(sys.argv) > 1 else 9
    if not os.environ.get("ACDC_RECORD"):
        print("set ACDC_RECORD to the directory the recorder writes to", file=sys.stderr)
        return 2
    path, digest, is_ref = reference.resolve(None)
    print(reference.describe(path, digest, is_ref))
    os.environ["ACDC_FSP"] = str(path)
    from core.dc.typecheck import typecheck
    from wrap.cli import setup_prover
    from wrap.service import Service
    p = setup_prover()
    try:
        svc = Service.of(p)
        svc.check("\n".join(doc(k)) + "\n")
        found = svc.issue_term(svc.target(f"issue :P{k}"), want_term=False)
        term = svc.session.issue_term(found.issue)
        print(f"k={k}: the issue term has {count(term)} nodes; replaying it", flush=True)
        typecheck(svc.session, term, f"tc{k}", f"P{k}", False)
    finally:
        p.close()
    print(f"recorded in {os.environ['ACDC_RECORD']}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
