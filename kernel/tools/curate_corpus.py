#!/usr/bin/env python3
"""Select the committed subset of the golden corpus (kernel/PLAN.md, 6.1).

    kernel/tools/curate_corpus.py FULL_DIR OUT_DIR [--budget BYTES]

FULL_DIR is what build_corpus.py wrote.  OUT_DIR receives the same layout
for a subset of at most BUDGET bytes (default 5 MB): every attempt of the
corpus scripts (kernel/corpus-src/: the census, the rules, the divergences)
and of the reviewers' adversarial step scripts (kernel/tests/adversarial/steps),
every certificate that kernel/SPEC.org or kernel/DIVERGENCES.org names
(never an attempt recorded from an ILTP problem: their redistribution is not
clearly permitted, plan item 17; they stay in FULL_DIR, reproducible),
every refused top-level command, the smallest attempt of every combination
of features (side, logic, fragment, referents, kinds of site, affine
binders, denials, who sent the term, outcome); then the rejections (refused
step, rejected term, shape mismatch, crash), those from the suite and the
scripts before those from replays in other logics; then the smallest
attempts of every combination in turn until the budget is spent.
"""
import argparse
import collections
import json
import re
import shutil
from pathlib import Path

#: Kept free for what is written beside the subset after it is chosen
#: (COVERAGE-full.org, CENSUS.org, EXAMPLES.org), so the directory stays
#: within the budget.
TABLES_RESERVE = 100_000

REJECTIONS = {"refused-step", "rejected-term", "shape-mismatch", "crashed"}


def signature(e):
    return (e["side"], e["logic"], e["minimal"], e["fragment"], e["referents"], e["obligations"] > 0,
            e["delegations"] > 0, e["affine"], e["deny"], e["sent"], e["outcome"])


def slim_trace(full: Path, cid: str) -> str:
    """The step trace with each step's proof term replaced by its hash
    (``proof-term-hash``, Fellowship's MD5 of the printed term); the term of
    the opening and the final state is kept in full."""
    out = []
    for line in (full / "traces" / f"{cid}.jsonl").read_text(encoding="utf-8").splitlines():
        record = json.loads(line)
        state = record.get("state")
        if isinstance(state, dict) and "proof-term" in state:
            state.pop("proof-term")
            state["proof-term-omitted"] = True
        out.append(json.dumps(record, ensure_ascii=False))
    return "\n".join(out) + "\n"


def size(full: Path, cid: str) -> int:
    cert = full / "certs" / f"{cid}.cert"
    return ((full / "certs" / f"{cid}.fsp").stat().st_size + len(slim_trace(full, cid).encode())
            + (cert.stat().st_size if cert.exists() else 0))


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("full", type=Path)
    ap.add_argument("out", type=Path)
    ap.add_argument("--budget", type=int, default=5_000_000)
    args = ap.parse_args()
    index = [json.loads(line) for line in (args.full / "index.jsonl").read_text().splitlines() if line]
    # an attempt costs its script, certificate, slimmed trace and index line
    sizes = {e["id"]: size(args.full, e["id"]) + len(json.dumps(e, ensure_ascii=False).encode()) + 1
             for e in index}
    chosen, spent = [], TABLES_RESERVE
    toplevel = (args.full / "toplevel.jsonl").read_bytes()
    spent += len(toplevel)

    def take(e):
        nonlocal spent
        if e["id"] in picked or spent + sizes[e["id"]] > args.budget:
            return False
        picked.add(e["id"]); chosen.append(e); spent += sizes[e["id"]]
        return True

    picked = set()
    # the attempts recorded from ILTP problems are not redistributed: the TPTP's terms require
    # permission for modified versions and ILTP states none (plan item 17; the G2 packet)
    index = [e for e in index if "iltp" not in e.get("origins", [])]
    # the corpus scripts of conditions 1 and 2 (census, rules in every logic) first, all of them
    for e in sorted((e for e in index if {"corpus-src", "adversarial"} & set(e.get("origins", []))),
                    key=lambda e: sizes[e["id"]]):
        take(e)
    # then every certificate SPEC or DIVERGENCES names as an example
    cited = set()
    for doc in ("SPEC.org", "DIVERGENCES.org"):
        path = Path(__file__).resolve().parents[1] / doc
        if path.exists():
            cited |= set(re.findall(r"\b[0-9a-f]{16}\b", path.read_text(encoding="utf-8")))
    for e in index:
        if e["id"] in cited:
            take(e)
    groups = collections.defaultdict(list)
    for e in sorted(index, key=lambda e: sizes[e["id"]]):
        groups[signature(e)].append(e)
    # then the smallest attempt of every feature combination
    for g in groups.values():
        for e in g:
            if take(e):
                break
    # then the rejections, those recorded from the suite and the scripts before those of the
    # replays in other logics (logic_variants.py makes thousands)
    for e in sorted((e for e in index if e["outcome"] in REJECTIONS),
                    key=lambda e: (e.get("origins") == ["variant"], sizes[e["id"]])):
        take(e)
    queues = [collections.deque(g) for g in groups.values()]
    while queues:
        progressed = False
        for q in queues:
            while q:
                if take(q.popleft()):
                    progressed = True
                    break
        queues = [q for q in queues if q]
        if not progressed:
            break
    if args.out.exists():
        shutil.rmtree(args.out / "certs", ignore_errors=True)
        shutil.rmtree(args.out / "traces", ignore_errors=True)
    (args.out / "certs").mkdir(parents=True, exist_ok=True)
    (args.out / "traces").mkdir(parents=True, exist_ok=True)
    for e in chosen:
        shutil.copy(args.full / "certs" / f"{e['id']}.fsp", args.out / "certs")
        if (args.full / "certs" / f"{e['id']}.cert").exists():
            shutil.copy(args.full / "certs" / f"{e['id']}.cert", args.out / "certs")
        (args.out / "traces" / f"{e['id']}.jsonl").write_text(slim_trace(args.full, e["id"]), encoding="utf-8")
    with (args.out / "index.jsonl").open("w", encoding="utf-8") as f:
        for e in chosen:
            f.write(json.dumps(e, ensure_ascii=False) + "\n")
    (args.out / "toplevel.jsonl").write_bytes(toplevel)
    shutil.copy(args.full / "COVERAGE.org", args.out / "COVERAGE-full.org")
    covered = {signature(e) for e in chosen}
    print(f"{len(chosen)} of {len(index)} attempts, {spent} bytes; {len(covered)} of {len(groups)} "
          f"feature combinations -> {args.out}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
