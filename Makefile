PYTHON ?= python3
VENV := .venv
PY := $(VENV)/bin/python
PIP := $(VENV)/bin/pip

ADF_BDD_VERSION := 0.3.0
ADF_BDD := $(VENV)/bin/adf-bdd

# BAss has no releases and no --version flag: pinned to a commit, which the
# `bass` target records in $(BASS_STAMP) (so a rerun skips the build; the
# solver audit, wrap/audit/labeller.py, reports it as BAss's version).
BASS_REPO := https://github.com/sybila/biodivine-bass
BASS_REV := 1366658cb1c7be653035ae2510851c11bf66c888
BASS_STAMP := $(VENV)/bass.rev

.PHONY: kernel venv install install-kernel reset-venv cli test test-all test-fellowship test-compare test-perf test-tm lint format typecheck binlink clean adf-bdd bass fsp kernel-corpus kernel-reader kernel-check kernel-growth

# Create the venv only if none exists: re-running `python3 -m venv` over a
# venv made by a different interpreter (e.g. uv's 3.12 vs Homebrew's 3.14)
# rewrites pyvenv.cfg and breaks it.
venv:
	@[ -x $(PY) ] || $(PYTHON) -m venv $(VENV)
	$(PY) -m pip install -U pip wheel

# BAss is a soft prerequisite: without it stable labellings fall back to
# adf-bdd, so a failed BAss build (no network, a build error) warns and the
# install goes on.
# The development install: the kernel, and the Fellowship route as well (the extra
# `fellowship`: pexpect and lark; fsp), which the suite tests too (kernel/PLAN.md M9).
install: venv adf-bdd fsp
	@$(MAKE) --no-print-directory bass || echo "warning: BAss was not built; stable labellings will come from adf-bdd (retry with: make bass)"
	$(PIP) install -e '.[fellowship]'
	$(PIP) install -r requirements-dev.txt
	$(MAKE) kernel

# The kernel alone (kernel/PLAN.md M9): no fsp, no pexpect, no lark.  The kernel's module is
# built with maturin, which needs Rust (https://rustup.rs) as adf-bdd does.
install-kernel: venv adf-bdd
	@$(MAKE) --no-print-directory bass || echo "warning: BAss was not built; stable labellings will come from adf-bdd (retry with: make bass)"
	$(PIP) install -e .
	$(PIP) install 'maturin>=1.9,<2'
	$(MAKE) kernel

# The kernel's Python module `aida_kernel` (kernel/PLAN.md, M5), built into the venv with
# maturin.  Without cargo it is not built, with a message: the wrapper then runs on the
# Fellowship route only (acdc --backend fellowship), which needs the extra `fellowship`.
# kernel/tools/source_stamp.py keys the build to the sources' contents (a copied tree can keep
# file times that hide a change from cargo).
kernel:
	@if command -v cargo >/dev/null 2>&1; then \
	  $(PY) kernel/tools/source_stamp.py check module && \
	  (cd kernel/crates/aida-kernel-py && VIRTUAL_ENV=$(abspath $(VENV)) PYO3_PYTHON=$(abspath $(PY)) \
	    $(abspath $(VENV))/bin/maturin develop --release -q) && \
	  $(PY) kernel/tools/source_stamp.py write module; \
	else echo "cargo not found: the kernel's Python module aida_kernel is not built"; fi

# Fellowship (wrap/fellowship/Makefile): native code where ocamlopt exists,
# bytecode otherwise (tasks.org, aida-fsp-native-build).  Without an OCaml
# compiler at all the tracked binary is kept, with a message.
fsp:
	@if command -v ocamlc >/dev/null 2>&1; then $(MAKE) -C wrap/fellowship; \
	else echo "ocamlc not found: keeping the tracked wrap/fellowship/fsp"; fi

# The ADF solver for grounded, complete and preferred labellings, and the
# fallback for stable (see tasks.org, aida-adf-bdd-primary and
# aida-bass-stable). Installed into the venv next to `acdc`, pinned.
# Requires a Rust toolchain (https://rustup.rs). No fallback exists: the
# labeller refuses to run without it.
adf-bdd:
	@command -v cargo >/dev/null 2>&1 || { echo "cargo not found: install Rust (https://rustup.rs) to build adf-bdd $(ADF_BDD_VERSION)"; exit 1; }
	cargo install adf-bdd-bin --version $(ADF_BDD_VERSION) --root $(VENV)

# The ADF solver for stable labellings (tasks.org, aida-bass-stable);
# without it stable falls back to adf-bdd. Pinned to a commit.
bass:
	@command -v cargo >/dev/null 2>&1 || { echo "cargo not found: install Rust (https://rustup.rs) to build BAss $(BASS_REV)"; exit 1; }
	@if [ -x $(VENV)/bin/BAss ] && [ "$$(cat $(BASS_STAMP) 2>/dev/null)" = "$(BASS_REV)" ]; then \
		echo "BAss $(BASS_REV) already installed"; \
	else \
		cargo install --git $(BASS_REPO) --rev $(BASS_REV) --locked --features build-binary --force --root $(VENV) \
		&& echo $(BASS_REV) > $(BASS_STAMP); \
	fi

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
test test-all test-fellowship test-compare test-perf test-tm: export ACDC_FSP := $(TEST_FSP)

test: install
	$(VENV)/bin/pytest -q -n auto tests

# Every test, the slow ones included: before a commit that touches sharing,
# unfolding, evaluation or the solver.
test-all: install
	$(VENV)/bin/pytest -q -n auto -m "slow or not slow" tests

# The suite on the Fellowship route whole (kernel/PLAN.md M9: `acdc --backend fellowship`,
# with Lark and the replayed type check), so that it stays tested after the cut-over.
test-fellowship: install
	ACDC_BACKEND=fellowship $(VENV)/bin/pytest -q -n auto tests

# The full comparison of the two routes (kernel/PLAN.md 4.4, G7 condition 3): every test, the
# slow ones included, with all three switches on shadow - the commands, the reading of the
# wrapper's syntax and the type check each done both ways and compared; a difference fails the
# test that caused it, and kernel/shadow-mismatches.jsonl (or ACDC_SHADOW_LOG) must not exist.
test-compare: install
	ACDC_BACKEND=shadow ACDC_PARSER=shadow ACDC_TYPECHECK_ROUTE=shadow \
	  $(VENV)/bin/pytest -q -n auto -m "slow or not slow" tests

# The performance tests (pytest marker `perf`) alone.
test-perf: install
	$(VENV)/bin/pytest -q -m perf tests

# The Tableau Machine difference tests (pytest marker `tm`; tests/tm): the
# course's and GLIF's implementations run by path, see tests/tm/tmlib.py.
test-tm: install
	$(VENV)/bin/pytest -q -m 'tm and not slow' tests/tm

# The kernel's golden corpus (kernel/PLAN.md, 6.1; G0 review, conditions 1-4).
# Everything is recorded (ACDC_RECORD) against this checkout's pinned
# Fellowship (kernel/reference-fsp.sha256), one command at a time with every
# step's full state (FSP_BATCH_REPLAY=0 FSP_QUIET_REPLAY=0; a batch of
# several commands is not answered over pipes):
#   1. the whole suite and every tracked .fspy script;
#   2. the corpus scripts of kernel/corpus-src/ (the refusal census, the rules
#      in every logic, the divergences) and the reviewers' adversarial step
#      scripts of kernel/tests/adversarial/steps, whose expectations must all
#      be met;
#   3. proofs of ILTP problems found by kernel/tools/iltp.py (the library is
#      downloaded once into kernel/third-party/, pinned by SHA-256, not tracked);
#   4. every attempt of 1-3 with at most 40 commands replayed in the other
#      three logics.
# kernel/corpus-full/ is regenerated and not tracked; kernel/corpus/ is the
# committed subset (at most 5 MB).  A failing test or script does not stop
# it: its refusals are corpus too.
KERNEL_RECORD := $(CURDIR)/kernel/corpus-full/record
KERNEL_THIRD_PARTY := $(CURDIR)/kernel/third-party
KERNEL_RECORD_ENV := ACDC_RECORD=$(KERNEL_RECORD) ACDC_FSP=$(CURDIR)/wrap/fellowship/fsp FSP_BATCH_REPLAY=0 FSP_QUIET_REPLAY=0
kernel-corpus: install
	$(PY) kernel/tools/reference.py
	rm -rf kernel/corpus-full
	-$(KERNEL_RECORD_ENV) $(VENV)/bin/pytest -q -n auto -m "slow or not slow" tests
	$(KERNEL_RECORD_ENV) $(PY) kernel/tools/record_scripts.py $(KERNEL_RECORD)
	$(PY) kernel/tools/run_corpus_src.py $(KERNEL_RECORD) kernel/corpus-src kernel/tests/adversarial/steps
	$(PY) -I kernel/tools/iltp.py fetch $(KERNEL_THIRD_PARTY)
	$(PY) -I kernel/tools/iltp.py generate $(KERNEL_THIRD_PARTY)/ILTP-v1.1.2-propositional kernel/corpus-full/generated/iltp
	$(PY) kernel/tools/run_corpus_src.py $(KERNEL_RECORD) kernel/corpus-full/generated/iltp
	$(PY) kernel/tools/build_corpus.py $(KERNEL_RECORD) kernel/corpus-full/base
	$(PY) kernel/tools/logic_variants.py $(KERNEL_RECORD) kernel/corpus-full/base
	$(PY) kernel/tools/build_corpus.py $(KERNEL_RECORD) kernel/corpus-full
	$(PY) kernel/tools/trace_to_cert.py kernel/corpus-full
	$(PY) kernel/tools/curate_corpus.py kernel/corpus-full kernel/corpus
	$(PY) kernel/tools/census_table.py $(KERNEL_RECORD) kernel/corpus-full > kernel/corpus/CENSUS.org
	$(PY) kernel/tools/census_table.py --examples kernel/corpus-full > kernel/corpus/EXAMPLES.org

# The kernel's reader (kernel/PLAN.md, M2): the Rust tests and lints, then the
# reader against the wrapper's grammar and printing, prop.py's substitution and
# Fellowship's answers, on the committed corpus, and live elim [t] probes through
# the pinned Fellowship.  On kernel/corpus-full (the
# Mac Mini) pass KERNEL_TRACES and KERNEL_TOPLEVEL.  The fuzz target is run by
# hand: cd kernel/fuzz && cargo +nightly fuzz run read_print -- -max_total_time=600
KERNEL_BIN := kernel/target/release/aida-kernel
KERNEL_TRACES ?= kernel/corpus/traces
KERNEL_TOPLEVEL ?= kernel/corpus/toplevel.jsonl
kernel-reader:
	cd kernel && cargo clippy --workspace --all-targets -- -D warnings && cargo test -q && cargo build --release -q
	$(PY) kernel/tools/parse_diff.py $(KERNEL_BIN) $(KERNEL_TRACES) $(KERNEL_TOPLEVEL)
	$(PY) kernel/tools/m2_checks.py $(KERNEL_BIN) subst $(KERNEL_TRACES)
	$(PY) kernel/tools/m2_checks.py $(KERNEL_BIN) sorts $(KERNEL_TRACES) $(KERNEL_TOPLEVEL)
	$(PY) kernel/tools/m2_checks.py $(KERNEL_BIN) probe --generated 5000

# M3 checker against the committed certificates. check_corpus.py also accepts the full corpus.
kernel-check:
	$(PY) kernel/tools/source_stamp.py check cli
	cd kernel && export PYO3_PYTHON=$(abspath $(PY)) && cargo clippy --workspace --all-targets -- -D warnings && cargo test -q && cargo build --release -q
	$(PY) kernel/tools/source_stamp.py write cli
	$(KERNEL_BIN) check kernel/tests/adversarial/terms/*.cert
	$(PY) kernel/tools/check_corpus.py $(KERNEL_BIN) kernel/corpus --log kernel/target/m3-corpus.log
	$(PY) kernel/tools/m3_properties.py $(KERNEL_BIN)

# The text route's growth (G2 review, condition 3; plan item 20): four shapes of closed
# proofs from 5,000 to 40,000, time per node within ±25 %.  Timing: run it on a quiet
# machine (the Mac Mini), not inside the default checks.
kernel-growth:
	cd kernel && cargo build --release -q
	$(PY) kernel/tools/check_text_growth.py $(KERNEL_BIN)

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
