"""Write the support-chain ADFs of this benchmark (adfs/chain_NNNN.adf).

AI-written (Claude Opus 5.5), 2026-12-08.  The same chains as
bench/perf-2026-11/scripts/adf_routes.py: P0 a presumption, each Pi an
obligation-supported argument from P(i-1); every statement is decided by
grounded, so stable has nothing to search and the cost is the solver's set-up.

    .venv/bin/python bench/stable-2026-12/scripts/make_chains.py [OUT_DIR]
"""
import logging
import os
import sys

sys.path.insert(0, os.getcwd())
logging.disable(logging.CRITICAL)

from core.comp.adf_label import graph_to_adf  # noqa: E402
from core.comp.oracle import diamond_export  # noqa: E402
from core.dc.debate_graph import DebateGraph, Edge, Source  # noqa: E402


def chain(n):
    g = DebateGraph()
    g.nodes["P0"] = "P0"
    g.add_edge(Edge("e0", "P0", "term", (), True))
    for i in range(1, n):
        g.nodes[f"P{i}"] = f"P{i}"
        g.add_edge(Edge(f"e{i}", f"P{i}", "term", (Source(f"P{i-1}", "term", "obligation", "1"),), False))
    return g


if __name__ == "__main__":
    out = sys.argv[1] if len(sys.argv) > 1 else "bench/stable-2026-12/adfs"
    for n in (100, 200, 400, 800, 1600, 3200):
        with open(os.path.join(out, f"chain_{n:04d}.adf"), "w") as fh:
            fh.write(diamond_export(graph_to_adf(chain(n), guard=False))[0])
