#!/usr/bin/env python3
"""Run the corpus scripts with the recorder on (gate G0, conditions 1 and 2).

    kernel/tools/run_corpus_src.py RECORD_DIR [SCRIPT_OR_DIR ...] [--fsp PATH]

A corpus script (``kernel/corpus-src/**/*.fsp``) is a sequence of
Fellowship commands, one per line, sent as they are to a fresh Fellowship
session (the backend, not the session layer: no elaboration of derived
connectives, no logic-head check, so Fellowship's own answer is recorded).
A refused command does not stop the script.

Comment lines (Fellowship's ``(* ... *)``) may say:

    (* logics: lk lj lk-minimal lj-minimal *)
        run the script once in each of these logics, the logic commands
        sent first; without it the script sets its own logic;
    (* expect: refused @tactics.ml:117 | A symbol named x is already defined *)
    (* expect[lj lj-minimal]: refused @tactics.ml:125 | is neither in your hypothesis *)
    (* expect: accepted *)
    (* expect: crash @core.ml:334 *)
        what the next command must get (in the logics named, or in all):
        a refusal whose message (error or note) contains the text, no error,
        or the end of the process.  The @FILE:LINE is the OCaml source of
        the message, used by kernel/tools/census_table.py.

Every run is recorded under the source ``SCRIPT`` or ``SCRIPT#LOGIC``.  The
outcome of every expectation goes to RECORD_DIR/expectations.jsonl; the
tool exits 1 if one is not met.
"""
import argparse
import json
import os
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))
sys.path.insert(0, str(Path(__file__).resolve().parent))
import reference  # noqa: E402

LOGIC_COMMANDS = {"lk": ["lk.", "full."], "lj": ["lj.", "full."],
                  "lk-minimal": ["lk.", "minimal."], "lj-minimal": ["lj.", "minimal."]}
_LOGICS = re.compile(r"^\(\*\s*logics:\s*(.*?)\s*\*\)$")
_EXPECT = re.compile(r"^\(\*\s*expect(?:\[([^\]]*)\])?:\s*(accepted|refused|crash|note)"
                     r"(?:\s*@(\S+))?\s*(?:\|\s*(.*?))?\s*\*\)$")


def parse(path: Path):
    """(logics or None, [(line number, command, [expectations])])."""
    logics, commands, pending = None, [], []
    for number, raw in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
        line = raw.strip()
        if not line:
            continue
        m = _LOGICS.match(line)
        if m:
            logics = m.group(1).split()
            continue
        m = _EXPECT.match(line)
        if m:
            only, kind, where, text = m.groups()
            pending.append({"logics": only.split() if only else None, "kind": kind,
                            "where": where, "text": text})
            continue
        if line.startswith("(*"):
            continue
        commands.append((number, line, pending))
        pending = []
    return logics, commands


def run_one(path: Path, logic, record: Path, fsp: Path):
    from wrap.backends.fellowship import FellowshipBackend
    from wrap.backends.base import ProverError
    relative = str(path.resolve().relative_to(ROOT)) if path.resolve().is_relative_to(ROOT) else str(path)
    source = relative + (f"#{logic}" if logic else "")
    env = dict(os.environ, FSP_MACHINE="1", ACDC_FSP=str(fsp), ACDC_RECORD=str(record),
               ACDC_RECORD_SOURCE=source)
    saved = {k: os.environ.get(k) for k in ("ACDC_RECORD", "ACDC_RECORD_SOURCE")}
    _, commands = parse(path)
    results = []
    # the recorder reads ACDC_RECORD and ACDC_RECORD_SOURCE from this process
    os.environ["ACDC_RECORD"], os.environ["ACDC_RECORD_SOURCE"] = str(record), source
    backend = FellowshipBackend(str(fsp), env)
    lost = None
    try:
        for command in (LOGIC_COMMANDS[logic] if logic else []):
            backend.state_of(backend.request(command), command_for_error=command)
        for number, command, expectations in commands:
            state, got = None, None
            if lost is None:
                try:
                    state = backend.state_of(backend.request(command), command_for_error=command)
                    got = {"errors": state.get("errors") or [], "notes": state.get("notes") or []}
                except ProverError as e:
                    lost = str(e)
                    got = {"lost": lost}
            for exp in expectations:
                if exp["logics"] and logic not in exp["logics"]:
                    continue
                if lost is not None and "lost" not in (got or {}):
                    ok = False
                elif exp["kind"] == "crash":
                    ok = "lost" in got
                elif exp["kind"] == "accepted":
                    ok = "lost" not in got and not got["errors"]
                else:                                   # refused or note
                    text = exp["text"] or ""
                    pool = got.get("errors", []) + (got.get("notes", []) if exp["kind"] in ("refused", "note") else [])
                    ok = "lost" not in got and any(text in m for m in pool) and (
                        exp["kind"] == "note" or bool(got["errors"]) or bool(got["notes"]))
                results.append(dict(exp, script=relative, logic=logic, line=number, command=command,
                                    got=got, ok=ok))
    finally:
        try:
            backend.close()
        except Exception:
            pass
        for k, v in saved.items():
            if v is None:
                os.environ.pop(k, None)
            else:
                os.environ[k] = v
    return results


def scripts_of(paths):
    out = []
    for p in paths:
        p = Path(p)
        out.extend(sorted(p.rglob("*.fsp")) if p.is_dir() else [p])
    return out


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("record", type=Path)
    ap.add_argument("scripts", nargs="*", default=[str(ROOT / "kernel" / "corpus-src")])
    reference.add_argument(ap)
    args = ap.parse_args()
    try:
        fsp, digest, is_reference = reference.resolve(args.fsp)
    except reference.NotTheReference as e:
        print(e, file=sys.stderr)
        return 1
    print(reference.describe(fsp, digest, is_reference), flush=True)
    args.record.mkdir(parents=True, exist_ok=True)
    runs = []
    for path in scripts_of(args.scripts):
        logics, _ = parse(path)
        runs.extend((path, logic) for logic in (logics or [None]))
    # one process at a time: the recorder takes its source from the environment
    results = []
    for path, logic in runs:
        results.extend(run_one(path, logic, args.record.resolve(), fsp))
    with (args.record / "expectations.jsonl").open("a", encoding="utf-8") as f:
        for r in results:
            f.write(json.dumps(r, ensure_ascii=False) + "\n")
    failed = [r for r in results if not r["ok"]]
    for r in failed:
        print(f"UNMET {r['script']}:{r['line']} [{r['logic']}] `{r['command']}` expected {r['kind']} "
              f"{r['text'] or ''} got {r['got']}", flush=True)
    print(f"{len(runs)} run(s) of {len({str(p) for p, _ in runs})} script(s); {len(results)} expectation(s), "
          f"{len(failed)} unmet; {reference.describe(fsp, digest, is_reference)}")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
