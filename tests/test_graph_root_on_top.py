"""A focused graph draws its issue on top.

An argument's, an issue's or a debate's graph has a dedicated root, the
issue.  Graphviz ranks nodes by the direction of the edges (rankdir=BT,
conclusions up), so in a graph with a cycle it reverses an edge of its own
choosing and could put another node on top.  ``GraphResult.root`` names
the issue's node and ``to_dot(root=...)`` pins it alone to the top rank.
"""

import io
import shutil
import subprocess
import warnings
from contextlib import redirect_stdout
from pathlib import Path

import pytest

from wrap.cli import execute_script, setup_prover
from wrap.service import Service

FIXTURE = Path(__file__).parent / "graph_root_cycle.fspy"


@pytest.fixture(scope="module")
def service():
    prover = setup_prover()
    with warnings.catch_warnings(), redirect_stdout(io.StringIO()):
        warnings.simplefilter("ignore")
        execute_script(prover, str(FIXTURE), strict=True, isolate=False,
                       render_files=False, stop_marker=False)
    yield Service.of(prover)
    prover.close()


def _graph(service, name, **kwargs):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        return service.graph(service.target(name), **kwargs)


def _heights(dot: str) -> dict:
    """Graphviz's y coordinate of every statement node (n…) and junction (e…)."""
    plain = subprocess.run(["dot", "-Tplain"], input=dot, capture_output=True,
                           text=True, check=True).stdout
    return {fields[1]: float(fields[3]) for fields in map(str.split, plain.splitlines())
            if fields[0] == "node" and fields[1][0] in "ne"}


def _node_id(graph, key) -> str:
    return f"n{list(graph.nodes).index(key)}"


@pytest.mark.parametrize("name, whole", [
    ("a_claim", False), ("a_duty", False), ("a_passed", False),   # argument graphs
    ("d_claim", False), ("d_claim", True),                  # a debate, its scope
])
def test_the_root_is_the_issue(service, name, whole):
    result = _graph(service, name, whole=whole)
    if result.debate is not None:
        issue = result.debate.issue[0]
    else:
        issue = service.session.issue_of(result.argument)[0]
    assert result.root == issue


def test_the_document_graph_has_no_root(service):
    assert _graph(service, "document").root is None


@pytest.mark.skipif(shutil.which("dot") is None, reason="Graphviz is not installed")
@pytest.mark.parametrize("name, whole", [
    ("a_claim", False), ("a_duty", False), ("a_passed", False), ("d_claim", False), ("d_claim", True),
])
def test_the_root_is_drawn_alone_on_top(service, name, whole):
    result = _graph(service, name, whole=whole)
    dot = result.graph.to_dot(order=result.order, order_source=result.order_source,
                              root=result.root)
    heights = _heights(dot)
    root = _node_id(result.graph, result.root)
    assert all(y < heights[root] for node, y in heights.items() if node != root), heights


@pytest.mark.skipif(shutil.which("dot") is None, reason="Graphviz is not installed")
def test_without_the_root_graphviz_puts_another_node_on_top(service):
    """The fixture shows the problem: left alone, Graphviz does not draw
    the issue of a_claim's graph on top."""
    result = _graph(service, "a_claim")
    heights = _heights(result.graph.to_dot(order=result.order, order_source=result.order_source))
    root = _node_id(result.graph, result.root)
    assert max(heights, key=heights.get) != root
