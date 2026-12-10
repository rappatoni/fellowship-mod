#!/usr/bin/env python3
"""The refusal census table of SPEC Part D (gate G0, condition 1).

    kernel/tools/census_table.py RECORD_DIR CORPUS_DIR > CENSUS.org
    kernel/tools/census_table.py --examples CORPUS_DIR > EXAMPLES.org

Joins what the corpus scripts expected (RECORD_DIR/expectations.jsonl,
written by run_corpus_src.py: the message, its OCaml source line, the
command) with where the recorded refusal is in the corpus
(CORPUS_DIR/refusals.jsonl, written by build_corpus.py: the certificate id
and step, or the id of the refused top-level command).  One row per
distinct (source line, message); the example is the first script that
provoked it, in classical logic where there is one.

``--examples``: for every theorem of every corpus script, the certificate
id recorded in each logic and its outcome (the examples SPEC Part A cites
as SCRIPT:THEOREM).
"""
import collections
import json
import re
import sys
from pathlib import Path

FRAGMENTS = Path(__file__).resolve().parent / "fellowship-message-fragments.txt"

#: The message fragments of kernel/tools/fellowship-message-fragments.txt that
#: no command of the kernel's input makes Fellowship answer with, and why.
#: Every other fragment must occur in a message the corpus recorded.
NOT_PROVOKED = {
    "interface of the fsp program (start-up, usage, options, help, machine mode): not an answer to a command": [
        "./fsp: no input file.@.", "./fsp: the input file does not have the .fsp extension@.",
        "<file> Keep the external proof traces into <file>.<prover extension>", "Launch the compiler",
        "Launch the toplevel", "Output symbols using plain ascii (default is unicode)",
        "Welcome! This is FSP version 0.1.0.@", "usage: fsp [ -t | [-c file.fsp] ] [option]",
        "machine quiet off", "machine quiet on", "machine snapshot", "discard all", "by default",
        "; echo Press enter to close this window",
        "|| touch .error) && echo \\\"Press ENTER to exit.\\\" && read'"],
    "human-mode printing of the proof state (print.ml:201-250), not in the machine payload's messages": [
        "Closed a branch. @", "Closed the last branch: @", "Proof completed!@", "Proof term: @",
        "subgoals generated. @", "yet to prove!@", "Standing by. @"],
    "natural-language and prover export (print.ml:58-165, instructions.ml:98-100; export and checkout, decision 10)": [
        "!!! The proof is classical; converted to the following LJ + EM proof:@", "%% Pvs script %% @.",
        "(* Coq script *) @.", "(* Isabelle script *)",
        "Require Import Classical. @.Implicit Arguments classic [P]. @.", "isatool usedir -b HOL",
        "External prover failure", "Natural language:@", "export natural natural", "checkout proof term",
        "written. Enjoy the reading.", "for confirmation.", "be the element of type", "by case hypothesis",
        "by definition of", "consider an arbitrary but fixed", "first case:", "second case:",
        "that satisfies the property", "we need to prove"],
    "a step not ported (decision 10): contraction, the tacticals, undo, focus and elim ... in": [
        "Contraction of a conclusion not allowed in intuitionistic logic.", "Not the right number of tactics.",
        "You have not even started! What do you want to undo?",
        "two identifiers: the name of the target formula and a new name for the current formula"],
    "no raise site (Goal_exists true, No_thm, Hyp_match; tactics.ml:94-104)": [
        "You cannot issue this command while a goal is being proved.",
        "is neither a proved theorem nor an axiom.", "is not in your list of hypothesis."],
    "a printing failure in human mode (print.ml:221), not a refusal": [
        "This is NOT supposed to happen. You get to spank the programmer.@."],
    "the human-mode wording of a lexical error (main.ml:80); the payload says Parse error: (provoked, census/10-parse.fsp)": [
        "Syntax error:"],
    "printed on standard output by elim at A - B in minimal logic (tactics.ml:390, DIVERGENCES D-13), not a message": [
        "Warning: in minimal logic (A - B) is no longer equivalent to (A /\\\\ ~B). You will probably get stuck."],
    "the note of a successful discard all (instructions.ml:102), not a refusal": [
        "Pulling out. Prover reset."],
}


def _norm(fragment: str) -> str:
    return re.sub(r"@[.\\]?|@$", "", fragment).replace("\\\\", "\\").strip()


def recorded_messages(record: Path) -> set:
    messages = set()
    for f in (record / "raw").glob("*.jsonl"):
        for line in f.open(encoding="utf-8"):
            r = json.loads(line)
            states = [st["state"] for st in r.get("steps", [])] + [r.get("state") or {}, r.get("opened") or {}]
            for st in states:
                for key in ("errors", "notes", "warnings"):
                    messages.update(st.get(key) or [])
    return messages


def fragment_check(record: Path) -> int:
    """Every fragment is recorded or classified; prints the section."""
    fragments = [l.rstrip("\n") for l in FRAGMENTS.read_text(encoding="utf-8").splitlines() if l.strip()]
    messages = recorded_messages(record)
    classified = {f: reason for reason, fs in NOT_PROVOKED.items() for f in fs}
    matched = [f for f in fragments if _norm(f) and any(_norm(f) in m for m in messages)]
    rest = [f for f in fragments if f not in matched]
    unclassified = [f for f in rest if f not in classified]
    print("\n* The message fragments (kernel/tools/fellowship-message-fragments.txt)\n")
    print(f"{len(fragments)} fragments: {len(matched)} occur in messages the corpus recorded; "
          f"{len(rest) - len(unclassified)} are not answers to the kernel's input, for these reasons; "
          f"{len(unclassified)} unclassified.\n")
    for reason, fs in NOT_PROVOKED.items():
        present = [f for f in fs if f in rest]
        if present:
            print(f"- {reason}: " + "; ".join(f"={f}=" for f in present))
    for f in unclassified:
        print(f"- UNCLASSIFIED: ={f}=")
    return len(unclassified)


LOGICS = ("lk", "lj", "lk-minimal", "lj-minimal")
ROOT = Path(__file__).resolve().parents[2]
_THEOREM = re.compile(r"\s*(?:anti)?theorem\s+([^\s:]+)\s*:")


def enclosing_theorem(script: Path, line: int):
    """The theorem a script line is sent in: the last one opened before it
    and not discarded, or None.  (A qed may be refused, so it does not
    close the theorem here; a top-level refusal is matched by its record.)"""
    current = None
    for text in script.read_text(encoding="utf-8").splitlines()[:line - 1]:
        m = _THEOREM.match(text)
        if m:
            current = m.group(1)
        elif text.strip() in ("discard theorem.", "discard all."):
            current = None
    return current


def examples(corpus: Path) -> None:
    table = {}
    for line in (corpus / "index.jsonl").read_text().splitlines():
        e = json.loads(line)
        for src in e.get("corpus_src", []):          # corpus scripts and adversarial step scripts
            script, _, logic = src.partition("#")
            header = json.loads((corpus / "traces" / f"{e['id']}.jsonl").open(encoding="utf-8").readline())
            words = header["statement"].split()
            name = words[1].rstrip(":") if len(words) > 1 else "?"
            # the logic it was recorded in (a script without a logics directive sets its own)
            recorded = ("lj" if e["logic"] == "lj" else "lk") + ("-minimal" if str(e["minimal"]) == "True" else "")
            table.setdefault(script, {}).setdefault(name, {})[logic or recorded] = f"{e['id']} {e['outcome']}"
    print("#+title: Recorded examples of the corpus scripts\n")
    print("Generated by kernel/tools/census_table.py --examples; an id is a certificate of kernel/corpus/"
          " (or of kernel/corpus-full/ if the curation left it out).\n")
    for script in sorted(table):
        print(f"* {script}\n")
        print("| theorem | " + " | ".join(LOGICS) + " |")
        print("|---|" + "---|" * len(LOGICS))
        for name, by_logic in table[script].items():
            print(f"| {name} | " + " | ".join(by_logic.get(l, "") for l in LOGICS) + " |")
        print()


def main() -> int:
    if len(sys.argv) == 3 and sys.argv[1] == "--examples":
        examples(Path(sys.argv[2]))
        return 0
    if len(sys.argv) != 3:
        print(__doc__)
        return 2
    record, corpus = Path(sys.argv[1]), Path(sys.argv[2])
    expectations = [json.loads(l) for l in (record / "expectations.jsonl").read_text().splitlines() if l]
    refusals = [json.loads(l) for l in (corpus / "refusals.jsonl").read_text().splitlines() if l]
    by_source = {}
    for r in refusals:
        for s in r["sources"]:
            by_source.setdefault((s, r["command"]), []).append(r)
    rows, statements, seen = {}, {}, collections.Counter()

    def statement_of(cid):
        if cid not in statements:
            trace = corpus / "traces" / f"{cid}.jsonl"
            header = json.loads(trace.open(encoding="utf-8").readline()) if trace.exists() else {}
            m = _THEOREM.match(header.get("statement", ""))
            statements[cid] = m.group(1) if m else None
        return statements[cid]

    for e in expectations:
        if e["kind"] not in ("refused", "crash") or not e["ok"] or not e["where"]:
            continue
        if not e["script"].startswith("kernel/corpus-src/") and not e["script"].startswith("kernel/tests/"):
            continue                    # generated scripts (ILTP) are not part of the census
        source = e["script"] + (f"#{e['logic']}" if e["logic"] else "")
        found = by_source.get((source, e["command"]), [])
        # one command can be sent twice in a script and refused for different reasons ...
        found = [r for r in found if e["text"] and e["text"] in r["message"]] or found
        # ... in different theorems ...
        theorem = enclosing_theorem(ROOT / e["script"], e["line"])
        if theorem:
            found = [r for r in found if r["where"] != "attempt" or statement_of(r["id"]) == theorem] or found
        # ... or twice in one theorem: the k-th expectation is the k-th refusal
        key = (source, theorem, e["command"], e["text"])
        found = sorted(found, key=lambda r: (r["where"] != "attempt", r.get("step", 0)))
        found = found[seen[key]:] or found
        seen[key] += 1
        where = (f"{found[0]['id']} step {found[0]['step']}" if found and found[0]["where"] == "attempt"
                 else f"top level {found[0]['id']}" if found else
                 ("process ended (no record)" if e["kind"] == "crash" else "not found"))
        key = (e["where"], e["text"] or "(the process ends)")
        rank = 0 if e["logic"] in (None, "lk") else 1
        if key not in rows or rank < rows[key][0]:
            rows[key] = (rank, e["command"], where, e["logic"] or "as set", f"{e['script']}:{e['line']}")
    print("| OCaml source | message | example command | recorded as | logic | script |")
    print("|---|---|---|---|---|---|")
    def order(item):
        (where, _), _ = item
        file, _, line = where.partition(":")
        return file, int(line) if line.isdigit() else 0
    for (where, message), (_, command, recorded, logic, script) in sorted(rows.items(), key=order):
        print(f"| {where} | {message} | ={command}= | {recorded} | {logic} | {script} |")
    missing = sum(1 for row in rows.values() if row[2] == "not found")
    unclassified = fragment_check(record)
    if missing or unclassified:
        print(f"{missing} refusal(s) without a record, {unclassified} fragment(s) unclassified", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
