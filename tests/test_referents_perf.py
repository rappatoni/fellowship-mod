"""Performance of instantiation on the unfolded route with referents
(pytest marker ``perf``; run with ``make test-perf``).  The other perf tests
cover the shared propositional route only.  Invariant I6 ("no new targets",
tasks.org aida-referents-invariants, adopted 2026-11-26): the instance
edges are at most generic statements x written statements."""

import time
import warnings

import pytest

from wrap.cli import setup_prover
from wrap.service import Service

pytestmark = pytest.mark.perf


def document(generics, facts):
    lines = ["lk.", "pipeline unfolded.", "declare person : type.",
             "declare " + ", ".join(f"c{i}" for i in range(facts)) + " : person.",
             "declare " + ", ".join(f"P{j}" for j in range(generics)) + " : person -> bool."]
    lines.append("declare Q : person -> bool.")
    for j in range(generics):
        # a generic rule with a premise: an edge, copied to each instance
        lines += [f"argument g{j} : P{j} [?x].", "cut (Q [?x]) h.", "by default.", "next.", "dixi."]
    for i in range(facts):
        for j in range(generics):
            lines += [f"argument f{i}_{j} : P{j} [c{i}].", "next.", "dixi."]
    return "\n".join(lines) + "\n"


@pytest.mark.parametrize("generics, facts", [(2, 4), (4, 8)])
def test_instance_edges_are_bounded_by_generics_times_written(generics, facts):
    prover = setup_prover()
    try:
        svc = Service.of(prover)
        svc.set_pipeline("unfolded")
        start = time.time()
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            report = svc.check(document(generics, facts))
        elapsed = time.time() - start
        assert report.ok
        copies = [e for e in prover.graph.edges if e.generic is not None]
        assert copies                                   # the rules reach their instances
        assert len({e.target_key for e in copies}) <= generics * facts
        print(f"\n{generics} generic x {facts} facts: {len(copies)} copies, "
              f"{len(prover.graph.nodes)} nodes, {elapsed:.2f} s")
    finally:
        prover.close()
