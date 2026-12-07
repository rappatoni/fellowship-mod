"""The kernel's Python module ``aida_kernel`` (kernel/PLAN.md M5, gate G4; plan item 23): deep
texts and terms do not end the interpreter, and the reviewer's certificates get the same
answer through the module as through ``aida-kernel check``.  Skipped where the module is not
built (``make kernel``).  AI-written (Claude Opus 5.5)."""

import shutil
import subprocess
import sys
from pathlib import Path

import pytest

aida_kernel = pytest.importorskip("aida_kernel")

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "kernel" / "tools"))
from check_text_growth import cut_chain, fo_chain, lam_chain  # noqa: E402

from core.ac import kernel_tree  # noqa: E402
from core.ac.syntax import parse  # noqa: E402


def _certificate(make, n, tmp_path):
    path, _nodes = make(tmp_path, n)
    return "".join(line for line in path.read_text().splitlines(keepends=True)
                   if not line.startswith("verdict "))


@pytest.mark.parametrize("make", [lam_chain, cut_chain, fo_chain], ids=["lam", "cut", "fo"])
def test_a_100000_node_chain_does_not_end_the_interpreter(make, tmp_path):
    # about three of the reader's levels per node: beyond its limit of 100,000 (SPEC Part C),
    # so refused with a message, on the module's deep stack, and the interpreter goes on
    with pytest.raises(ValueError, match="nested less deeply"):
        aida_kernel.check_direct(_certificate(make, 100_000, tmp_path))


@pytest.mark.parametrize("make", [lam_chain, cut_chain, fo_chain], ids=["lam", "cut", "fo"])
def test_the_deepest_chain_the_reader_admits_is_checked(make, tmp_path):
    # the checker, substitution and the release of the term recurse once per level (plan
    # item 23): 30,000 nodes, near the reader's limit, on the module's deep stack
    verdict, sites = aida_kernel.check_direct(_certificate(make, 30_000, tmp_path))
    assert (verdict, sites) == ("accepted strict", [])


def test_text_nested_too_deeply_is_refused_not_a_crash():
    with pytest.raises(ValueError, match="nested less deeply"):
        aida_kernel.parse_wrapper_tree("(" * 200_000 + "A" + ")" * 200_000, "prop")


def test_a_deep_proof_term_becomes_objects_without_recursion():
    n = 50_000
    term = kernel_tree.parse("".join(f"\\x{i}:A." for i in range(n)) + "x0", "term")
    depth = 0
    while hasattr(term, "term"):
        term, depth = term.term, depth + 1
    assert depth == n and term.name == "x0"


def test_the_kernel_reads_the_wrapper_grammar_as_lark_does():
    for text, start in [("-A -> true-A", "prop"), ("forall x,y:N, P x [f y]", "prop"),
                        ("μk:A.<x:A||k>", "term"), ("\\y:A.(x:N).e*t", "term"), ("?x*e", "context")]:
        assert kernel_tree.shape(kernel_tree.parse(text, start)) == kernel_tree.shape(parse(text, start))


ADVERSARIAL = sorted((ROOT / "kernel" / "tests" / "adversarial" / "terms").glob("*.cert"))


@pytest.mark.skipif(shutil.which("cargo") is None and not (ROOT / "kernel/target/release/aida-kernel").exists(),
                    reason="no aida-kernel binary")
@pytest.mark.parametrize("cert", ADVERSARIAL, ids=[c.stem for c in ADVERSARIAL])
def test_the_reviewers_certificates_through_the_module_as_through_the_tool(cert):
    binary = ROOT / "kernel" / "target" / "release" / "aida-kernel"
    if not binary.exists():
        pytest.skip("aida-kernel not built (make kernel-check)")
    tool = subprocess.run([str(binary), "check", str(cert)], capture_output=True, text=True)
    assert tool.returncode == 0, tool.stdout + tool.stderr
    reported = tool.stdout.strip().split(": ", 1)[1]
    assert aida_kernel.check_certificate(cert.read_text()) == reported
