"""Compile every argument, debate and the document graph of each given
document to the ADF AIDA's labeller would hand the solver, and write it to
OUT_DIR as <stem>__<target>.adf.  No solver is run.

Usage (from the repository root):
  PYTHONPATH=.:eval .venv/bin/python harvest.py OUT_DIR FILE.fspy ...
"""
import os, re, sys, signal

from aida_env import setup_prover, Service
from core.comp.adf_label import graph_to_adf
from core.comp.oracle import diamond_export


class Slow(Exception):
    pass


def alarm(*_):
    raise Slow()


def main():
    out_dir, files = sys.argv[1], sys.argv[2:]
    os.makedirs(out_dir, exist_ok=True)
    signal.signal(signal.SIGALRM, alarm)
    for path in files:
        stem = re.sub(r"\W", "_", os.path.splitext(os.path.basename(path))[0])
        svc = Service.of(setup_prover())
        try:
            signal.alarm(300)
            svc.check(open(path).read())
            inv = svc.inventory()
            targets = [x.name for x in inv.arguments if x.in_document] + [d.name for d in inv.debates]
            targets.append("document")
            written = 0
            for name in targets:
                try:
                    g = svc.graph(name).graph
                    adf = graph_to_adf(g, guard=False)
                except Exception as ex:  # refused graphs are skipped
                    print(f"   {path} {name}: {type(ex).__name__}: {str(ex)[:120]}")
                    continue
                if not adf.statements:
                    continue
                text, _ = diamond_export(adf)
                safe = re.sub(r"\W", "_", name)
                with open(os.path.join(out_dir, f"{stem}__{safe}.adf"), "w") as fh:
                    fh.write(text)
                written += 1
            signal.alarm(0)
            print(f"{path}: {written} ADF(s)", flush=True)
        except Slow:
            print(f"{path}: skipped after 300 s", flush=True)
        except Exception as ex:
            signal.alarm(0)
            print(f"{path}: {type(ex).__name__}: {str(ex)[:160]}", flush=True)


if __name__ == "__main__":
    main()
