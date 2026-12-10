#!/usr/bin/env python3
"""Replay recorded attempts in the other logics, with the recorder on.

    kernel/tools/logic_variants.py RECORD_DIR CORPUS_DIR [--max-steps N] [--jobs N] [--fsp PATH]

Most of the corpus is recorded in classical logic, because AIDA's debates
are.  Every attempt of CORPUS_DIR (build_corpus.py's output) with at most
``--max-steps`` commands is sent again, command by command, in each of the
other three logic settings of ``lk``/``lj`` x full/minimal: the same
environment, statement and commands.  Fellowship decides what happens: a
classical proof replayed in lj is refused at the first command that needs
a conclusion lj dropped, a proof using ex falso is refused in minimal
logic, and the rest is accepted.  Each replay is recorded under the source
``variant:ID#LOGIC`` (ID: the attempt replayed).  Attempts of the corpus
scripts and of the ILTP scripts are left out: they already run in all four
logics.
"""
import argparse
import json
import os
import sys
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))
sys.path.insert(0, str(Path(__file__).resolve().parent))
import reference  # noqa: E402

SETTINGS = {(False, False): "lk", (True, False): "lj", (False, True): "lk-minimal", (True, True): "lj-minimal"}
COMMANDS = {"lk": ["lk.", "full."], "lj": ["lj.", "full."], "lk-minimal": ["lk.", "minimal."],
            "lj-minimal": ["lj.", "minimal."]}


def replay(trace: str, logic: str, record: str, fsp: str) -> int:
    lines = Path(trace).read_text(encoding="utf-8").splitlines()
    header, steps = json.loads(lines[0]), [json.loads(l)["command"] for l in lines[1:-1]]
    os.environ["ACDC_RECORD"] = record
    os.environ["ACDC_RECORD_SOURCE"] = f"variant:{header['id']}#{logic}"
    from wrap.backends.fellowship import FellowshipBackend
    from wrap.backends.base import ProverError
    backend = FellowshipBackend(fsp, dict(os.environ, FSP_MACHINE="1", ACDC_FSP=fsp))
    sent = 0
    try:
        for command in COMMANDS[logic] + header["env"] + [header["statement"]] + steps:
            backend.state_of(backend.request(command), command_for_error=command)
            sent += 1
    except ProverError:
        pass
    finally:
        try:
            backend.close()
        except Exception:
            pass
    return sent


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("record", type=Path)
    ap.add_argument("corpus", type=Path)
    ap.add_argument("--max-steps", type=int, default=40)
    ap.add_argument("--jobs", type=int, default=max(1, (os.cpu_count() or 2) - 1))
    reference.add_argument(ap)
    args = ap.parse_args()
    try:
        fsp, digest, is_reference = reference.resolve(args.fsp)
    except reference.NotTheReference as e:
        print(e, file=sys.stderr)
        return 1
    print(reference.describe(fsp, digest, is_reference), flush=True)
    args.record.mkdir(parents=True, exist_ok=True)
    tasks = []
    for line in (args.corpus / "index.jsonl").read_text().splitlines():
        e = json.loads(line)
        # the corpus scripts and the ILTP scripts already run in all four logics
        if e["steps"] > args.max_steps or set(e.get("origins", [])) & {"variant", "corpus-src", "iltp"}:
            continue
        own = e["logic"], e["minimal"]
        for (lj, minimal), logic in SETTINGS.items():
            if (("lj" if lj else "lk"), minimal) != own:
                tasks.append((str(args.corpus / "traces" / f"{e['id']}.jsonl"), logic))
    with ProcessPoolExecutor(args.jobs) as pool:
        sent = list(pool.map(replay, [t for t, _ in tasks], [l for _, l in tasks],
                             [str(args.record.resolve())] * len(tasks), [str(fsp)] * len(tasks), chunksize=16))
    print(f"{len(tasks)} replay(s), {sum(sent)} command(s) sent; {reference.describe(fsp, digest, is_reference)}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
