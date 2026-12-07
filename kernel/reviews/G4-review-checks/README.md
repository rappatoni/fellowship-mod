# The reviewer's checks for gate G4

AI-written (Claude Fable 5.2, the reviewing session), 2026-12-07. Everything here was run on
the Mac Mini in `/tmp/g4-fable`, a `git archive` of `b869e6e`, with the module `aida_kernel`
built from that copy (`maturin build --release`, unpacked to `/tmp/g4-fable/site` and put
first on `PYTHONPATH`), the implementer's virtual environment for Python, and the Mac Mini's
pinned Fellowship through `ACDC_FSP`. The scripts are run from the copy's root. `G4-review.md`
says what each result means.

## The two type-check routes on wrong terms (review 2.1, 2.2, 2.6)

- `route_mutants.py` — unfolds every statement of every script, changes each term both
  routes accept in one place, and sends the changed term through the replay and the direct
  route. In the version here it also compares the sites the kernel reports with the sites of
  the term (the column `sites`), which the direct route does not do.
- `route-mutants.jsonl.gz` — its rows for all 335 scripts (81,858 changed terms), made by the
  version before the column `sites` was added; `mutants_summary.py`, `mutants_classify.py`
  and their output `mutants-summary.log`.
- `route-mutants-sites.jsonl.gz` — the rows of a second run on 244 scripts with the column
  `sites` (46,008 changed terms); `sites_summary.py`, `sites-summary.log`.
- `beat_case.py`, `beat_case.log` — the one changed term the replay refuses although the
  sites agree: what Fellowship rebuilt.
- `one_statement.py`, `one-fol.log` — both routes on the unchanged statements of
  `lib/fol.fspy`, with the certificate the direct route writes; `sort-paren.fsp`, the same
  declaration given to Fellowship (it answers `Parse error` at line 4).

## The module (review section 1, 2.4)

- `module_checks.py` — very deep and odd inputs, each in a process of its own; whether
  another Python thread runs while the kernel works; 64 threads at once.
  `module_checks-first.log` is the first run (in it some of my certificates were wrongly
  written: an axiom declared without parentheses, a witness with brackets; the script here
  has them right); `module_checks.log` is the run of the script as it is here.
- `growth_args.py`, `growth_args.log` — the time of a check against the number of arguments
  of one application.
- `panic_patch.py`, `panic_run.py`, `panic_run.log` — a scratch copy of the module with
  three functions that go wrong on purpose (a panic, a panic while the interpreter is held,
  a recursion without end), and what the caller gets.

## The reader of the wrapper's grammar against Lark (review 2.3)

- `parser_fuzz.py` — three sources of text: every short token sequence, random derivations
  of the grammar with a few tokens changed, random strings of special characters.
  `parser-grammar.log`, `parser-chars.log`, `parser-short.log` are the counts;
  `parser-differences.jsonl` has the texts both read to different trees and the shortest 40
  of each kind that one reader refuses.

## The shadow run (review 2.5, 2.7)

- `shape_blind.py`, `shape_blind.log` — the exact types of the two readers' trees, and a
  planted difference through the shadow mode.
- `wrong_modules.py`, `wrong-modules.log` — the module built from a checker with one
  deliberate fault, under the suite on shadow and under `route_mutants.py`.
- `failed-default.txt`, `failed-kernel.txt`, `failed-shadow.txt` — the failing tests of the
  whole suite (slow tests included, eight workers) on the three settings;
  `suite-shadow-stats.jsonl` the comparisons counted in the shadow run.

## The rest

- `m5-bench-fable.jsonl`, `bench-load-before.txt`, `bench-load-after.txt` — the benchmark
  rows of `bench/kernel-2026-12/m5_bench.py --runs 5` on the idle Mac Mini.
- `generator-mutants-910000.log` — G3 condition 2 on seeds the implementer did not use.
- `mini_run.sh` — the order in which the longer runs were queued.
