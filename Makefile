PYTHON ?= python3
VENV := .venv
PY := $(VENV)/bin/python
PIP := $(VENV)/bin/pip

ADF_BDD_VERSION := 0.3.0
ADF_BDD := $(VENV)/bin/adf-bdd

.PHONY: venv install reset-venv cli test test-all test-perf test-tm lint format typecheck binlink clean adf-bdd

# Create the venv only if none exists: re-running `python3 -m venv` over a
# venv made by a different interpreter (e.g. uv's 3.12 vs Homebrew's 3.14)
# rewrites pyvenv.cfg and breaks it.
venv:
	@[ -x $(PY) ] || $(PYTHON) -m venv $(VENV)
	$(PY) -m pip install -U pip wheel

install: venv adf-bdd
	$(PIP) install -e .
	$(PIP) install -r requirements-dev.txt

# The ADF solver used as the primary labeller (see tasks.org,
# aida-adf-bdd-primary). Installed into the venv next to `acdc`, pinned.
# Requires a Rust toolchain (https://rustup.rs). No fallback exists: the
# labeller refuses to run without it.
adf-bdd:
	@command -v cargo >/dev/null 2>&1 || { echo "cargo not found: install Rust (https://rustup.rs) to build adf-bdd $(ADF_BDD_VERSION)"; exit 1; }
	cargo install adf-bdd-bin --version $(ADF_BDD_VERSION) --root $(VENV)

reset-venv:
	rm -rf $(VENV)
	$(MAKE) install

# Run the console script without activating the venv
cli: install
	$(VENV)/bin/acdc $(ARGS)

# The tests run against this checkout's Fellowship, whatever ACDC_FSP is in
# the shell: a shell profile that points ACDC_FSP at one checkout would
# otherwise make every other worktree test that checkout's binary.  To test
# another binary on purpose: make test TEST_FSP=/absolute/path/to/fsp
TEST_FSP ?= $(CURDIR)/wrap/fellowship/fsp
test test-all test-perf test-tm: export ACDC_FSP := $(TEST_FSP)

test: install
	$(VENV)/bin/pytest -q -n auto tests

# Every test, the slow ones included: before a commit that touches sharing,
# unfolding, evaluation or the solver.
test-all: install
	$(VENV)/bin/pytest -q -n auto -m "slow or not slow" tests

# The performance tests (pytest marker `perf`) alone.
test-perf: install
	$(VENV)/bin/pytest -q -m perf tests

# The Tableau Machine difference tests (pytest marker `tm`; tests/tm): the
# course's and GLIF's implementations run by path, see tests/tm/tmlib.py.
test-tm: install
	$(VENV)/bin/pytest -q -m 'tm and not slow' tests/tm

lint: install
	$(VENV)/bin/ruff check core pres wrap tests

format: install
	$(VENV)/bin/black core pres wrap tests

typecheck: install
	$(VENV)/bin/mypy core pres wrap

# Optional: short local command
binlink:
	ln -sf .venv/bin/acdc acdc

clean:
	rm -rf $(VENV) .pytest_cache .mypy_cache build dist *.egg-info
	find . -type d -name "__pycache__" -exec rm -rf {} +
PYTHON ?= python3
