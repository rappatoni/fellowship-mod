# tests/conftest.py
from pathlib import Path
import pytest
import os
import logging
import subprocess
from types import SimpleNamespace
import tempfile

# The background audit (wrap/audit/) is off in the suite, whatever the shell
# says, and looks at an empty directory of its own: a test must never queue
# work, start a worker, open an issue, or see the author's real alarms.  The
# audit's own tests switch it on with monkeypatch.
os.environ["ACDC_AUDIT"] = "off"
os.environ["ACDC_AUDIT_ISSUES"] = "off"
os.environ["ACDC_AUDIT_DIR"] = tempfile.mkdtemp(prefix="acdc-audit-tests-")


from wrap.cli import (
    configure_logging_cli,
    execute_script,
    interactive_mode,
    setup_prover,
    render_argument_cmd,
    main,
)
from wrap.prover import ProverWrapper, ProverError, MachinePayloadError
from core.dc.argument import Argument

PYTEST_TODO = ("Add version of trees with natural language renderings; update/tweak natural language renderings; implement multiple undercuts, support, and rebut; add support for the '-' connective; "
               "then implement scenarios.")

DEFAULT_SCRIPTS = [
    "render_evaluate.fspy",
    "tactics.fspy",
    "test1.fspy",
    "counterarguments_and_undercut.fspy",
    "multiple_undercuts.fspy",
    "multiple_supports_stack_vs_queue.fspy",
    # The first-order fixtures.
    "fo_forall.fspy",
    "fo_exists_forall.fspy",
    # The runnable rationality-postulate fixtures (tests/rationality/).
    "rationality/self_attack.fspy",
    "rationality/even_loop.fspy",
    "rationality/contested.fspy",
    "rationality/two_witnesses.fspy",
    "rationality/cyclic_undercut.fspy",
    "rationality/document_attack.fspy",
    "rationality/even_loop_lk.fspy",
    "rationality/self_attack_lk.fspy",
    "rationality/modus_tollens.fspy",
    # CLI surface of the fragment pipeline: graph / label / evaluate.
    "label_evaluate.fspy",
]

def make_assert_log(logger: logging.Logger):
    """Return an assertion helper bound to the given logger."""
    def _assert_log(cond: bool, msg: str) -> None:
        if cond:
            logger.debug("assertion passed: %s", msg)
        else:
            logger.error("assertion failed: %s", msg)
        assert cond, msg
    return _assert_log

def pytest_addoption(parser: pytest.Parser) -> None:
    parser.addoption(
        "--script",
        action="append",
        default=None,
        help="Path to a .fspy script to run (can be passed multiple times). "
             "If omitted, the default suite is run."
    )

@pytest.fixture(scope="session", autouse=True)
def no_graph_files():
    """Ten fixtures under tests/ carry `graph ... show` or `tree`.  Without
    this the suite writes a PNG per fixture into the working directory and
    opens a viewer for each.  ACDC_NO_RENDER stops the writing; the commands
    log an indented text view of the graph instead."""
    os.environ.setdefault("ACDC_NO_RENDER", "1")


@pytest.fixture(scope="session", autouse=True)
def require_adf_bdd():
    """The debate labeller is adf-bdd, with no fallback (tasks.org,
    aida-adf-bdd-primary).  Fail the session up front, once and clearly,
    rather than letting every labelling test fail with the same message."""
    from core.comp.oracle import resolve_adf_bdd
    resolve_adf_bdd()


@pytest.fixture(scope="session", autouse=True)
def require_bass():
    """Stable labellings come from BAss (tasks.org, aida-bass-stable).  The
    product falls back to adf-bdd without it, but the suite must test the
    route users get from `make install`: fail up front, once and clearly."""
    from core.comp.oracle import resolve_bass
    resolve_bass()


@pytest.fixture(scope="session", autouse=True)
def solver_answers_once():
    """adf-bdd is asked the same question over and over: 93% of its calls in
    a run of the suite repeat one already made.  Answer a repeat from memory;
    the first call of each input still runs the solver.  Only the solver
    module's view of `subprocess` changes."""
    from core.comp import oracle
    answers = {}

    def run(command, **options):
        key = (tuple(command[:-1]), Path(command[-1]).read_text())
        if key not in answers:
            answer = subprocess.run(command, **options)
            if answer.returncode:
                return answer
            answers[key] = answer
        return answers[key]

    patch = pytest.MonkeyPatch()
    patch.setattr(oracle, "subprocess", SimpleNamespace(run=run, TimeoutExpired=subprocess.TimeoutExpired))
    yield
    patch.undo()


@pytest.fixture(scope="session")
def prover():
    """Launch a *single* FSP process for the whole test session."""
    os.environ.setdefault("FSP_MACHINE", "1")   # force machine mode
    pw = setup_prover()
    yield pw
    pw.close()

@pytest.fixture(scope="session")
def script_paths(request) -> list[Path]:
    """Resolve the list of .fspy scripts to run."""
    provided = request.config.getoption("--script")
    if provided:
        candidates = [Path(p) for p in provided]
    else:
        candidates = [Path(__file__).parent / s for s in DEFAULT_SCRIPTS]

    resolved = []
    for c in candidates:
        if c.exists():
            resolved.append(c)
            continue
        # Fallback to CWD if not next to the test file
        alt = Path.cwd() / c.name
        if alt.exists():
            resolved.append(alt)
        else:
            raise FileNotFoundError(
                f"Could not find script '{c}'. Tried: {c} and {alt}"
            )
    return resolved


def pytest_collection_modifyitems(config, items):
    """Mark the tests of slow_tests.txt (made by tools/list_slow_tests.py)
    `slow`.  A test renamed since just runs by default, which is the safe way
    for the list to go stale."""
    listed = (Path(__file__).parent / "slow_tests.txt").read_text().splitlines()
    slow = {line for line in listed if line and not line.startswith("#")}
    for item in items:
        if item.nodeid in slow:
            item.add_marker(pytest.mark.slow)


def pytest_report_header(config):
    return f"TODO: {PYTEST_TODO}"


def pytest_sessionstart(session):
    """Refuse to run against a Fellowship that does not know discourse
    referents: ACDC_FSP may point at another checkout's binary, and tests
    that never state a referent would pass against it silently."""
    from wrap import kernel_env
    from wrap.cli import resolve_fsp_path
    if kernel_env.setting("backend") == "kernel":
        return                                   # no Fellowship is asked (kernel/PLAN.md M7)
    prover = setup_prover()
    try:
        for line in ("lk.", "declare S : type.", "declare Q : S -> bool."):
            prover.send_command(line)
        try:
            out = prover.send_command("theorem referent_guard : (Q [?x] -> Q [?x]).")
            refused = out.get("errors")
        except Exception as e:                      # a parse error
            refused = str(e)
    finally:
        prover.close()
    if refused:
        pytest.exit(f"The Fellowship binary {resolve_fsp_path()} does not accept discourse "
                    f"referents ({refused}); build this checkout's (make -C wrap/fellowship) "
                    f"or point ACDC_FSP at it.", returncode=3)

@pytest.fixture(autouse=True)
def shadow_mismatches_fail_the_test():
    """Under a shadow route (``ACDC_PARSER=shadow``, kernel/PLAN.md M5) a difference between
    the reference and the kernel fails the test that caused it."""
    from core.ac import kernel_tree

    kernel_tree.MISMATCHES.clear()
    yield
    if kernel_tree.MISMATCHES:
        found = list(kernel_tree.MISMATCHES)
        kernel_tree.MISMATCHES.clear()
        pytest.fail(f"{len(found)} shadow mismatch(es); the first: {found[0]}", pytrace=False)


@pytest.fixture(autouse=True)
def no_printed_term_read_under_the_kernel_backend(monkeypatch):
    """Under ACDC_BACKEND=kernel a step's term reaches the wrapper as the engine's tree
    (kernel/PLAN.md 4.4, plan item 34 c): reading the printed term instead fails the test."""
    from wrap import kernel_env
    if kernel_env.setting("backend") == "kernel":
        from core.dc import argument
        monkeypatch.setattr(argument, "PRINTED_TERM_GUARD", True)


@pytest.fixture(autouse=True)
def no_fellowship_under_the_kernel_backend(request, monkeypatch):
    """Under ACDC_BACKEND=kernel (kernel/PLAN.md M7) no test starts a Fellowship process, except
    one marked ``fellowship``: it tests Fellowship itself (its process, transport, recorder,
    what its payload reports) and runs on the Fellowship backend whatever ACDC_BACKEND says."""
    from wrap import kernel_env
    from wrap.backends import fellowship
    marked = request.node.get_closest_marker("fellowship") is not None
    if marked and kernel_env.setting("backend") in ("kernel", "shadow"):
        monkeypatch.setenv("ACDC_BACKEND", "fellowship")
    kernel_run = kernel_env.setting("backend") == "kernel"
    before = fellowship.SPAWNED
    yield
    if kernel_run and fellowship.SPAWNED > before and not marked:
        pytest.fail(f"{fellowship.SPAWNED - before} Fellowship process(es) started under "
                    f"ACDC_BACKEND=kernel", pytrace=False)


@pytest.fixture(autouse=True)
def fresh_document(request):
    """Every test that uses the session-wide `prover` starts on a fresh
    document (wrap/document.py): nothing a test registers or declares leaks
    into the next.  Tests with a prover of their own are fresh anyway."""
    defs = request.node._fixtureinfo.name2fixturedefs.get("prover")
    if defs and defs[-1].scope == "session":       # not a module's own `prover`
        request.getfixturevalue("prover").new_document()
    yield
