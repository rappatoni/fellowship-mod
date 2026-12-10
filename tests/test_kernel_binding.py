"""The kernel's Python module ``aida_kernel`` (kernel/PLAN.md M5, gate G4; plan item 23): deep
texts and terms do not end the interpreter, and the reviewer's certificates get the same
answer through the module as through ``aida-kernel check``; and the G4 conditions 2 to 5
(the direct route's sites, sorts with brackets, the reader of the wrapper's grammar against
Lark, left chains and the depth limit).  Skipped where the module is not built
(``make kernel``).  AI-written (Claude Opus 5.5)."""

import json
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
SUPERSEDED = {line.split()[0] for line in
              (ROOT / "kernel" / "tests" / "superseded-by-decision.txt").read_text().splitlines()
              if line.strip() and not line.startswith("#")}


@pytest.mark.skipif(shutil.which("cargo") is None and not (ROOT / "kernel/target/release/aida-kernel").exists(),
                    reason="no aida-kernel binary")
@pytest.mark.parametrize("cert", ADVERSARIAL, ids=[c.stem for c in ADVERSARIAL])
def test_the_reviewers_certificates_through_the_module_as_through_the_tool(cert):
    binary = ROOT / "kernel" / "target" / "release" / "aida-kernel"
    if not binary.exists():
        pytest.skip("aida-kernel not built (make kernel-check)")
    tool = subprocess.run([str(binary), "check", str(cert)], capture_output=True, text=True)
    if cert.name in SUPERSEDED:
        # superseded by a decision of the author (kernel/tests/superseded-by-decision.txt): the
        # certificate's own verdict is no longer the kernel's, and the module says so as the tool does
        assert tool.returncode != 0
        why = tool.stderr.strip().split(": FAIL ", 1)[1].splitlines()[0]
        with pytest.raises(Exception) as excinfo:
            aida_kernel.check_certificate(cert.read_text())
        assert why in str(excinfo.value)
        return
    assert tool.returncode == 0, tool.stdout + tool.stderr
    reported = tool.stdout.strip().split(": ", 1)[1]
    assert aida_kernel.check_certificate(cert.read_text()) == reported


# -- G4 conditions (kernel/reviews/G4-review.md section 5) ----------------------------------

G4_TEXTS = [json.loads(line) for line in
            (ROOT / "tests" / "kernel_reader" / "g4-parser-differences.jsonl").read_text().splitlines()]


def _read(reader, text, start):
    try:
        return kernel_tree.shape(reader(text, start))
    except Exception:
        return "refused"


@pytest.mark.parametrize("row", G4_TEXTS, ids=[f"{i}-{r['start']}" for i, r in enumerate(G4_TEXTS)])
def test_the_reviewers_texts_are_read_as_lark_reads_them(row):
    # condition 4: a first-order application beginning with a bracket, a destructor to the
    # left of `*` in a proof, chains of λs and destructors (review 2.3)
    from core.ac.syntax import _parse_lark
    assert _read(kernel_tree.parse, row["text"], row["start"]) == _read(_parse_lark, row["text"], row["start"])


@pytest.mark.parametrize("text, start", [
    ("A" + " - A" * 200_000, "prop"),
    ("P" + " a" * 200_000, "prop"),
    ("f" + " a" * 200_000, "foterm"),
    # about 90,000 levels of brackets (three each), then a chain that passes the limit inside
    ("(" * 30_000 + "A" + " - A" * 60_000 + ")" * 30_000, "prop"),
], ids=["subtractions", "arguments", "applications", "brackets-and-subtractions"])
def test_a_left_chain_deeper_than_the_limit_is_refused(text, start):
    # condition 5: chains built in a loop count towards the depth (review 2.4)
    with pytest.raises(ValueError, match="nested less deeply"):
        aida_kernel.parse_wrapper_tree(text, start)


def test_a_left_chain_within_the_limit_is_read():
    tree = aida_kernel.parse_wrapper_tree("A" + " - A" * 50_000, "prop")
    depth = 0
    while tree[0] == "PBin":
        tree, depth = tree[1], depth + 1
    assert depth == 50_000


def test_a_statement_with_a_left_chain_deeper_than_the_limit_is_refused():
    statement = "A" + " - A" * 200_000
    certificate = ("aida-certificate 1\nid deep-subtractions\nlogic lk full\ndeclare A : bool.\n"
                   f"statement theorem t : ({statement}).\nside proof\nterm-origin caller\nterm ?1\n")
    with pytest.raises(ValueError, match="nested less deeply"):
        aida_kernel.check_direct(certificate)


def _fresh(*lines):
    import warnings
    from wrap.cli import setup_prover
    from wrap.interpreter import Interpreter
    prover = setup_prover()
    interpreter = Interpreter(prover)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        for line in lines:
            for outcome in interpreter.run(line):
                assert outcome.status in ("ok", "comment"), (line, outcome.message)
    return prover


def _site_nodes(term):
    from core.ac.ast import Deleg, Geled, Goal, Laog, ProofTerm
    found, stack = [], [term]
    while stack:
        n = stack.pop()
        if isinstance(n, (Goal, Laog, Deleg, Geled)):
            found.append(n)
        stack.extend(c for c in (getattr(n, "term", None), getattr(n, "context", None)) if isinstance(c, ProofTerm))
    return found


class TestTheDirectRouteComparesSites:
    """Condition 2 (review 2.1; plan items 28, 31 a): the sites the kernel reports against the
    term's own, by kind, side and proposition; a site without a proposition is refused."""

    @pytest.fixture(scope="class")
    def case(self):
        from core.dc.unfold import unfold
        prover = _fresh("lk.", "declare P0, P1 : bool.", "declare r : (P0 -> P1).",
                        "argument a0 : (P0).", "by default.", "dixi.",
                        "argument a1 : (P1).", "cut (P0 -> P1) th.", "axiom r.", "elim.", "next.", "moxia.", "dixi.")
        doc = prover.graph
        statement = next(s for s in doc.statements() if doc.nodes[s[0]] == "P1" and s[1] == "term")
        yield prover, unfold(doc, statement)
        prover.close()

    def check(self, prover, term, route):
        from core.dc.typecheck import _typecheck_direct, _typecheck_replay
        (_typecheck_direct if route == "direct" else _typecheck_replay)(prover, term, "t", "P1", False)

    def test_the_unchanged_term_is_accepted_on_both_routes(self, case):
        prover, term = case
        assert _site_nodes(term), "the fixture has no site"
        self.check(prover, term, "replay")
        self.check(prover, term, "direct")

    @pytest.mark.parametrize("change", ["another proposition", "no proposition"])
    def test_a_site_with_a_wrong_or_no_proposition_is_refused_on_both_routes(self, case, change):
        from copy import deepcopy
        from core.dc.typecheck import TypeCheckFailed
        prover, term = case
        changed = deepcopy(term)
        site = _site_nodes(changed)[0]
        site.prop = None if change == "no proposition" else ("P1" if str(site.prop).strip("() ") == "P0" else "P0")
        with pytest.raises(TypeCheckFailed):
            self.check(prover, changed, "replay")
        with pytest.raises(TypeCheckFailed, match="sites differ"):
            self.check(prover, changed, "direct")


def test_a_sort_taking_a_function_is_written_with_brackets():
    # condition 3 and plan item 31 b (review 2.2): Fellowship's language groups sorts with
    # brackets only; the direct route's certificate and a registered debate's session read it
    from core.ac.prop_render import sort_to_command
    from core.dc.typecheck import _typecheck_direct, _typecheck_replay
    from core.dc.unfold import unfold
    from wrap.debate_session import declaration_command
    assert sort_to_command("(termf->form)->form") == "[termf -> form] -> form"
    assert sort_to_command("((A->B)->C)->D") == "[[A -> B] -> C] -> D"
    assert sort_to_command("N -> N -> bool") == "N -> N -> bool"
    prover = _fresh("lk.", "declare form, termf : type.", "declare forallf : [termf -> form] -> form.",
                    "declare holds : form -> bool.", "declare phi : termf -> form.",
                    "argument a : (holds (forallf phi)).", "by default.", "dixi.",
                    'register debate r : holds (forallf phi).',
                    'term "μx:holds (forallf phi).<?1:holds (forallf phi)||x>".', "cedat tempus.")
    try:
        assert declaration_command("forallf", prover.declarations["forallf"]) == \
            "declare forallf : [termf -> form] -> form."
        assert "r" in prover.debates
        doc = prover.graph
        statement = next(s for s in doc.statements() if s[1] == "term")
        term = unfold(doc, statement)
        _typecheck_replay(prover, term, "t", doc.nodes[statement[0]], False)
        _typecheck_direct(prover, term, "t", doc.nodes[statement[0]], False)
    finally:
        prover.close()
