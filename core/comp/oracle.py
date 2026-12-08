"""Naive ADF oracle: trust level 3 of propositional-fragment-plan.org.

This module transcribes the abstract-dialectical-framework definitions used
by debate-graph-spec.org as directly as possible.  It is *deliberately*
exponential: interpretations are enumerated, the characteristic operator is
evaluated by enumerating completions, and the grounded interpretation is
found by filtering, not by fixpoint iteration.  Correctness by inspection
is the design goal; do not optimize this module, and do not import
production algorithms into it.

Three-valued interpretations map statements to True, False, or None, where
None means undecided (UNDEC).

Also provides the exporter to the DIAMOND-family input format, and the
harness of the two third-party solvers the labeller uses, adf-bdd and
BAss (both untrusted; see the section at the end).
"""

import logging
import os
import re
import shutil
import subprocess
import tempfile
import time
from itertools import product
from typing import Mapping, Optional

from core.logging_util import TRACE

logger = logging.getLogger(__name__)

# ---------------------------------------------------------------------------
# Formulas
#
# A formula is a nested tuple:
#   ("const", bool)
#   ("var", statement_name)
#   ("not", formula)
#   ("and", (formula, ...))     empty conjunction is true
#   ("or", (formula, ...))      empty disjunction is false
# ---------------------------------------------------------------------------

def const(value: bool):
    return ("const", bool(value))

def var(name: str):
    return ("var", name)

def neg(f):
    return ("not", f)

def conj(*fs):
    return ("and", tuple(fs))

def disj(*fs):
    return ("or", tuple(fs))


def eval_formula(f, valuation: Mapping[str, bool]) -> bool:
    """Two-valued evaluation of a formula under a total valuation."""
    tag = f[0]
    if tag == "const":
        return f[1]
    if tag == "var":
        return valuation[f[1]]
    if tag == "not":
        return not eval_formula(f[1], valuation)
    if tag == "and":
        return all(eval_formula(g, valuation) for g in f[1])
    if tag == "or":
        return any(eval_formula(g, valuation) for g in f[1])
    raise ValueError(f"Unknown formula tag: {tag!r}")


def formula_vars(f) -> set:
    tag = f[0]
    if tag == "const":
        return set()
    if tag == "var":
        return {f[1]}
    if tag == "not":
        return formula_vars(f[1])
    if tag in ("and", "or"):
        out = set()
        for g in f[1]:
            out |= formula_vars(g)
        return out
    raise ValueError(f"Unknown formula tag: {tag!r}")


# ---------------------------------------------------------------------------
# ADFs
# ---------------------------------------------------------------------------

#: Statement-count guard: 3^n interpretations times 2^n completions each.
MAX_ORACLE_STATEMENTS = 14


class ADF:
    """An abstract dialectical framework: statements + acceptance conditions.

    ``statements`` fixes the order used everywhere (export, enumeration).
    ``ac`` maps every statement to its acceptance condition, a formula over
    (a subset of) the statements.
    """

    def __init__(self, statements, ac, *, guard: bool = True):
        """``guard=False`` lifts the statement-count limit.  Only the
        adf-bdd path may do that: the enumeration functions below are
        exponential and must never see an unguarded large ADF."""
        self.statements = tuple(statements)
        self.ac = dict(ac)
        if len(set(self.statements)) != len(self.statements):
            raise ValueError("Duplicate statement names")
        missing = [s for s in self.statements if s not in self.ac]
        if missing:
            raise ValueError(f"Statements without acceptance condition: {missing}")
        extra = [s for s in self.ac if s not in self.statements]
        if extra:
            raise ValueError(f"Acceptance conditions for unknown statements: {extra}")
        for s in self.statements:
            unknown = formula_vars(self.ac[s]) - set(self.statements)
            if unknown:
                raise ValueError(
                    f"Acceptance condition of {s!r} mentions unknown statements: {sorted(unknown)}"
                )
        if guard and len(self.statements) > MAX_ORACLE_STATEMENTS:
            raise ValueError(
                f"Naive oracle is limited to {MAX_ORACLE_STATEMENTS} statements "
                f"(got {len(self.statements)}); it enumerates interpretations "
                f"by design and is meant for fixture-scale graphs only."
            )

    # -- parents / acyclicity ------------------------------------------------

    def parents(self, s: str) -> set:
        return formula_vars(self.ac[s])

    def is_acyclic(self) -> bool:
        """True iff the parent relation has no directed cycle (DFS, three colors)."""
        WHITE, GRAY, BLACK = 0, 1, 2
        color = {s: WHITE for s in self.statements}

        def visit(s) -> bool:
            color[s] = GRAY
            for p in self.parents(s):
                if color[p] == GRAY:
                    return False
                if color[p] == WHITE and not visit(p):
                    return False
            color[s] = BLACK
            return True

        return all(visit(s) for s in self.statements if color[s] == WHITE)


# ---------------------------------------------------------------------------
# Two-valued semantics
# ---------------------------------------------------------------------------

def two_valued_interpretations(adf: ADF):
    """All total valuations statement -> bool, in a fixed order."""
    for bits in product((True, False), repeat=len(adf.statements)):
        yield dict(zip(adf.statements, bits))


def two_valued_models(adf: ADF):
    """Valuations v with v(s) = v(AC_s) for every statement s."""
    return [
        v
        for v in two_valued_interpretations(adf)
        if all(v[s] == eval_formula(adf.ac[s], v) for s in adf.statements)
    ]


# ---------------------------------------------------------------------------
# Three-valued semantics
# ---------------------------------------------------------------------------

def three_valued_interpretations(adf: ADF):
    for values in product((True, False, None), repeat=len(adf.statements)):
        yield dict(zip(adf.statements, values))


def completions(adf: ADF, v: Mapping[str, Optional[bool]]):
    """All two-valued valuations agreeing with v on its decided statements."""
    undecided = [s for s in adf.statements if v[s] is None]
    for bits in product((True, False), repeat=len(undecided)):
        w = dict(v)
        w.update(zip(undecided, bits))
        yield w


def gamma(adf: ADF, v: Mapping[str, Optional[bool]]):
    """The characteristic (consensus) operator.

    gamma(v)(s) is True if AC_s holds under every completion of v, False if
    it fails under every completion, and None otherwise.
    """
    out = {}
    for s in adf.statements:
        results = {eval_formula(adf.ac[s], w) for w in completions(adf, v)}
        out[s] = True if results == {True} else False if results == {False} else None
    return out


def complete_interpretations(adf: ADF):
    """Three-valued v with gamma(v) = v."""
    return [v for v in three_valued_interpretations(adf) if gamma(adf, v) == v]


def leq_information(v, w) -> bool:
    """v <=_i w: everywhere v is decided, w agrees."""
    return all(v[s] is None or v[s] == w[s] for s in v)


def grounded_interpretation(adf: ADF):
    """The <=_i-least complete interpretation.

    Found by filtering, per the definition: among all complete
    interpretations, the one below all others.  Uniqueness and existence
    are asserted, not assumed silently.
    """
    complete = complete_interpretations(adf)
    least = [v for v in complete if all(leq_information(v, w) for w in complete)]
    if len(least) != 1:
        raise AssertionError(
            f"Grounded interpretation not unique: found {len(least)} <=_i-least "
            f"complete interpretations (theory guarantees exactly one)."
        )
    return least[0]


# ---------------------------------------------------------------------------
# DIAMOND-format export (input format of adf-bdd / DIAMOND / YADF)
#
# Statements become s(s1). ... in the order of adf.statements; acceptance
# conditions become ac(si, <prefix formula>). with binary and/or, neg, and
# the constants c(v) / c(f).  Arbitrary proposition strings are mapped to
# safe atoms s1..sn; the mapping is returned alongside the text.
# ---------------------------------------------------------------------------

def _diamond_formula(f, name_map: Mapping[str, str]) -> str:
    tag = f[0]
    if tag == "const":
        return "c(v)" if f[1] else "c(f)"
    if tag == "var":
        return name_map[f[1]]
    if tag == "not":
        return f"neg({_diamond_formula(f[1], name_map)})"
    if tag == "and":
        parts = [_diamond_formula(g, name_map) for g in f[1]]
        if not parts:
            return "c(v)"
        out = parts[-1]
        for p in reversed(parts[:-1]):
            out = f"and({p},{out})"
        return out
    if tag == "or":
        parts = [_diamond_formula(g, name_map) for g in f[1]]
        if not parts:
            return "c(f)"
        out = parts[-1]
        for p in reversed(parts[:-1]):
            out = f"or({p},{out})"
        return out
    raise ValueError(f"Unknown formula tag: {tag!r}")


def diamond_export(adf: ADF):
    """Render the ADF in DIAMOND input format.

    Returns (text, name_map) where name_map maps each statement to the safe
    atom (s1..sn) used in the text.
    """
    name_map = {s: f"s{i + 1}" for i, s in enumerate(adf.statements)}
    lines = [f"s({name_map[s]})." for s in adf.statements]
    for s in adf.statements:
        lines.append(f"ac({name_map[s]},{_diamond_formula(adf.ac[s], name_map)}).")
    return "\n".join(lines) + "\n", name_map


# ---------------------------------------------------------------------------
# Third-party solvers: adf-bdd (ellmau/adf-obdd) and BAss (sybila/biodivine-bass)
#
# Both are untrusted (tasks.org, aida-bass-stable): neither is the reference.
# A background audit has each re-check the other at random
# (wrap/audit/labeller.py; aida-labeller-cross-audit).  adf-bdd labels grounded, complete and
# preferred; BAss labels stable, with adf-bdd as its fallback.
#
# adf-bdd, CLI and output locked against adf-bdd-bin 0.3.0:
#   adf-bdd -q --lx --lib naive --grd <file>   one line:  u(s1) T(s2) F(s3)
#   adf-bdd -q --lx --lib naive --com <file>   one such line per complete model
#   adf-bdd -q --lx --lib naive --stm <file>   one such line per stable model
# BAss, locked against commit 1366658 (no releases; no --version flag):
#   BAss --stable|--complete|--preferred <file>  one line per model: t(s1) f(s2) u(s3)
#   A line "... (showing N/M models)" appears only under -n, never passed here.
#   An unknown flag is refused (exit 2), so empty output always means "no
#   model"; a panic (e.g. on an empty file) is exit 101.
# ---------------------------------------------------------------------------

_ADF_BDD_MODES = {"grounded": "--grd", "complete": "--com", "stable": "--stm"}
_ADF_BDD_TOKEN = re.compile(r"([TFu])\((\w+)\)")
_ADF_BDD_VALUE = {"T": True, "F": False, "u": None}

_BASS_MODES = {"stable": "--stable", "complete": "--complete", "preferred": "--preferred"}
_BASS_TOKEN = re.compile(r"([tfu])\((\w+)\)")
_BASS_VALUE = {"t": True, "f": False, "u": None}


ADF_BDD_SEARCH_ORDER = (
    "ADF_BDD_BIN",
    "<active venv>/bin/adf-bdd",
    "./.venv/bin/adf-bdd",
    "adf-bdd on PATH",
    "~/.cargo/bin/adf-bdd",
)

BASS_SEARCH_ORDER = (
    "BASS_BIN",
    "<active venv>/bin/BAss",
    "./.venv/bin/BAss",
    "BAss on PATH",
    "~/.cargo/bin/BAss",
)


def _find_solver(binary: str, env_var: str) -> Optional[str]:
    """Path to a solver binary, or None.  Mirrors the Fellowship binary's
    resolution: environment variable, packaged location (the active virtual
    environment, where `make install` puts it), repo-local venv, PATH, then
    a plain `cargo install` location."""
    import sys
    env = os.environ.get(env_var)
    if env and os.path.isfile(env) and os.access(env, os.X_OK):
        return env
    for candidate in (
        os.path.join(sys.prefix, "bin", binary),
        os.path.join(os.getcwd(), ".venv", "bin", binary),
    ):
        if os.path.isfile(candidate) and os.access(candidate, os.X_OK):
            return candidate
    on_path = shutil.which(binary)
    if on_path:
        return on_path
    cargo = os.path.expanduser(f"~/.cargo/bin/{binary}")
    if os.path.isfile(cargo) and os.access(cargo, os.X_OK):
        return cargo
    return None


def find_adf_bdd() -> Optional[str]:
    """Path to the adf-bdd binary, or None (search order ADF_BDD_SEARCH_ORDER)."""
    return _find_solver("adf-bdd", "ADF_BDD_BIN")


def find_bass() -> Optional[str]:
    """Path to the BAss binary, or None (search order BASS_SEARCH_ORDER)."""
    return _find_solver("BAss", "BASS_BIN")


class SolverNotFound(RuntimeError):
    """A solver the labeller needs is not installed."""


class SolverTimeout(RuntimeError):
    """A solver did not finish within ADF_BDD_TIMEOUT seconds (default 120)."""


class SolverFailed(RuntimeError):
    """A solver ran but its answer cannot be used: a non-zero exit, output
    not in the locked format, or a failed self-test."""


class AdfBddNotFound(SolverNotFound):
    """The labeller needs adf-bdd and it is not installed.  No fallback."""


class AdfBddTimeout(SolverTimeout):
    """adf-bdd did not finish within ADF_BDD_TIMEOUT seconds (default 120)."""


class BassNotFound(SolverNotFound):
    """BAss is not installed; stable labellings fall back to adf-bdd."""


class BassTimeout(SolverTimeout):
    """BAss did not finish within ADF_BDD_TIMEOUT seconds (default 120)."""


class BassFailed(SolverFailed):
    """BAss ran but its answer cannot be used; stable falls back to adf-bdd."""


def resolve_adf_bdd() -> str:
    """Path to adf-bdd, or raise AdfBddNotFound with the search order."""
    found = find_adf_bdd()
    if found is None:
        raise AdfBddNotFound(
            "adf-bdd binary not found. Run `make install` (or `make adf-bdd`) "
            "to build it into the venv, or set ADF_BDD_BIN. Searched: "
            + ", ".join(ADF_BDD_SEARCH_ORDER)
            + ". There is no fallback labeller."
        )
    return found


def resolve_bass() -> str:
    """Path to BAss, or raise BassNotFound with the search order."""
    found = find_bass()
    if found is None:
        raise BassNotFound(
            "BAss binary not found. Run `make install` (or `make bass`) to build "
            "it into the venv, or set BASS_BIN. Searched: "
            + ", ".join(BASS_SEARCH_ORDER) + "."
        )
    return found


def solver_budget() -> float:
    """Seconds one labelling may take: ADF_BDD_TIMEOUT (default 120), for
    adf-bdd and BAss alike."""
    return float(os.getenv("ADF_BDD_TIMEOUT", "120"))


def _run_solver(solver: str, argv, adf: ADF, mode: str, timeout_error, failed,
                timeout: Optional[float] = None):
    """Write ``adf`` in DIAMOND format to a temporary file, run ``argv`` with
    the file appended, and return (completed process, atom -> statement).
    Raises ``timeout_error`` after ``timeout`` seconds (default
    ``solver_budget()``), and ``failed`` if the binary cannot be started
    (wrong architecture, no interpreter for a script, ...)."""
    text, name_map = diamond_export(adf)
    reverse = {v: k for k, v in name_map.items()}
    with tempfile.NamedTemporaryFile("w", suffix=".adf", delete=False) as fh:
        fh.write(text)
        path = fh.name
    if logger.isEnabledFor(TRACE):
        logger.log(TRACE, "  solver: %d statement(s) written to %s", len(adf.statements), path)
        for original, atom in name_map.items():
            logger.log(TRACE, "    solver: %s = %s", atom, original)
        for line in text.splitlines():
            logger.log(TRACE, "    solver: %s", line)
    started = time.perf_counter()
    timeout = solver_budget() if timeout is None else timeout
    try:
        proc = subprocess.run(list(argv) + [path], capture_output=True, text=True, timeout=timeout)
    except subprocess.TimeoutExpired as e:
        raise timeout_error(
            f"{solver} found no {mode} labellings of {len(adf.statements)} statement(s) within "
            f"{timeout:g} s (ADF_BDD_TIMEOUT); grounded is usually still available"
        ) from e
    except OSError as e:
        raise failed(f"{solver} could not be started ({argv[0]}): {e}") from e
    finally:
        os.unlink(path)
    elapsed = 1000 * (time.perf_counter() - started)
    logger.debug("solver: %s %s on %d statement(s), exit %d, %.0f ms (%s)",
                 solver, mode, len(adf.statements), proc.returncode, elapsed, argv[0])
    if logger.isEnabledFor(TRACE):
        for line in proc.stdout.splitlines():
            logger.log(TRACE, "  solver: %s", line)
    return proc, reverse


def _parse_models(solver: str, stdout: str, token, values, reverse, statements, failed):
    """Interpretations (dicts to True/False/None) from a solver's output, one
    per line that names statements.  Raises ``failed`` on a truncated
    listing, an unknown atom, or a line that does not cover every statement:
    a malformed answer must never pass for a labelling."""
    interpretations = []
    for line in stdout.splitlines():
        if line.startswith("..."):
            raise failed(f"{solver} truncated its list of models: {line!r}")
        tokens = token.findall(line)
        if not tokens:
            continue
        unknown = [atom for _, atom in tokens if atom not in reverse]
        if unknown:
            raise failed(f"{solver} output names unknown statement(s) {unknown}: {line!r}")
        v = {reverse[atom]: values[mark] for mark, atom in tokens}
        if set(v) != set(statements):
            raise failed(f"{solver} output line does not cover all statements: {line!r}")
        interpretations.append(v)
    return interpretations


def run_adf_bdd(adf: ADF, mode: str = "grounded", binary: Optional[str] = None,
                timeout: Optional[float] = None):
    """Run adf-bdd on the exported ADF; interpretations on original names.

    Returns a list of three-valued interpretations (dicts to True/False/None).
    Raises AdfBddNotFound if the binary is missing, AdfBddTimeout after
    ``timeout`` seconds (default ADF_BDD_TIMEOUT), and SolverFailed (a
    RuntimeError) if it cannot start, fails, or its output is not in the
    locked format - never a silently wrong answer.
    """
    if mode not in _ADF_BDD_MODES:
        raise ValueError(f"mode must be one of {sorted(_ADF_BDD_MODES)}, got {mode!r}")
    if not adf.statements:
        # adf-bdd panics on an empty input file (exit 101, "Parsing Error").
        # The answer needs no solver: an ADF with no statements has exactly
        # one interpretation, the empty one, and it is grounded, complete and
        # stable alike.  Reached by `graph document` on a file that records
        # no AIDA arguments, e.g. plain Fellowship theorems.
        logger.debug("solver: no statements; the empty interpretation, adf-bdd not run")
        return [{}]
    binary = binary or resolve_adf_bdd()
    if not (os.path.isfile(binary) and os.access(binary, os.X_OK)):
        raise AdfBddNotFound(f"adf-bdd binary is not executable: {binary}")
    # --lib naive: measured 2026-09-16, the default hybrid backend grows
    # ~quartically on plain chains (9.8 s at 301 statements) while naive
    # takes 178 ms with identical output.
    proc, reverse = _run_solver("adf-bdd", [binary, "-q", "--lx", "--lib", "naive", _ADF_BDD_MODES[mode]],
                                adf, mode, AdfBddTimeout, SolverFailed, timeout)
    if proc.returncode != 0:
        raise SolverFailed(f"adf-bdd failed ({proc.returncode}): {proc.stderr.strip()}")
    interpretations = _parse_models("adf-bdd", proc.stdout, _ADF_BDD_TOKEN, _ADF_BDD_VALUE,
                                    reverse, adf.statements, SolverFailed)
    if not interpretations and mode == "grounded":
        raise SolverFailed(f"adf-bdd produced no grounded model: {proc.stdout!r}")
    return interpretations


#: Binaries whose self-test gave a definite answer in this process: path ->
#: None if it passed, else the wrong answer it gave.  A timeout, a crash or
#: a binary that cannot start is not cached: the next call tries again.
_BASS_CHECKED: dict = {}


def _bass_selftest(binary: str, timeout: Optional[float] = None) -> None:
    """The two-statement even loop must have exactly its two stable models.
    Catches a wrong or broken binary on the search path before its answer is
    taken for a labelling.  Raises BassFailed (or BassTimeout)."""
    if binary not in _BASS_CHECKED:
        loop = ADF(["a", "b"], {"a": neg(var("b")), "b": neg(var("a"))}, guard=False)
        expected = {frozenset({"a": True, "b": False}.items()),
                    frozenset({"a": False, "b": True}.items())}
        proc, reverse = _run_solver("BAss", [binary, "--stable"], loop, "self-test",
                                    BassTimeout, BassFailed, timeout)
        if proc.returncode != 0:
            raise BassFailed(f"BAss self-test failed for {binary}: exit {proc.returncode}: "
                             f"{proc.stderr.strip()[:300]}")
        try:
            found = _parse_models("BAss", proc.stdout, _BASS_TOKEN, _BASS_VALUE,
                                  reverse, loop.statements, BassFailed)
            if {frozenset(v.items()) for v in found} != expected or len(found) != 2:
                raise BassFailed(f"the even loop gave {found}, expected its two stable models")
            _BASS_CHECKED[binary] = None
            logger.debug("solver: BAss self-test passed (%s)", binary)
        except BassFailed as e:                     # a definite wrong answer: cached
            _BASS_CHECKED[binary] = str(e)
    reason = _BASS_CHECKED[binary]
    if reason is not None:
        raise BassFailed(f"BAss self-test failed for {binary}: {reason}")


def run_bass(adf: ADF, mode: str = "stable", binary: Optional[str] = None,
             timeout: Optional[float] = None):
    """Run BAss on the exported ADF; interpretations on original names.

    ``mode``: stable, complete or preferred (BAss has no grounded mode).
    Raises BassNotFound if the binary is missing, BassTimeout when the self-
    test and the call together exceed ``timeout`` seconds (default
    ADF_BDD_TIMEOUT), and BassFailed if BAss cannot start, fails the
    self-test, exits non-zero, or its output is not in the locked format.
    An empty list means no model: BAss refuses unknown flags, so empty
    output cannot be a flag it ignored.
    """
    if mode not in _BASS_MODES:
        raise ValueError(f"mode must be one of {sorted(_BASS_MODES)}, got {mode!r}")
    if not adf.statements:
        # BAss panics on an empty input file (exit 101); see run_adf_bdd.
        logger.debug("solver: no statements; the empty interpretation, BAss not run")
        return [{}]
    binary = binary or resolve_bass()
    if not (os.path.isfile(binary) and os.access(binary, os.X_OK)):
        raise BassNotFound(f"BAss binary is not executable: {binary}")
    deadline = time.monotonic() + (solver_budget() if timeout is None else timeout)
    _bass_selftest(binary, max(deadline - time.monotonic(), 0.1))
    proc, reverse = _run_solver("BAss", [binary, _BASS_MODES[mode]], adf, mode, BassTimeout,
                                BassFailed, max(deadline - time.monotonic(), 0.1))
    if proc.returncode != 0:
        raise BassFailed(f"BAss failed ({proc.returncode}): {proc.stderr.strip()[:500]}")
    return _parse_models("BAss", proc.stdout, _BASS_TOKEN, _BASS_VALUE,
                         reverse, adf.statements, BassFailed)
