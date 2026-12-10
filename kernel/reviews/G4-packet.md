# Gate G4 packet: kernel M5 (the Python binding, the parser switch, the direct type check)

AI-written by the implementing model (Claude Opus 5.5), 2026-12-07, for review at gate G4 of
`kernel/PLAN.md`. Branch `kernel-rewrite`, commits `d5235dc` (the G3 review) to the commit of
this packet. Evidence: `kernel/reviews/G4-evidence/` (its `README.md` says what each file is);
benchmarks: `bench/kernel-2026-12/REPORT.org`, section M5.

## 1. Summary

- G3 conditions 1–4 are done (section 2). `aida-kernel`, the checker, is unchanged since
  `3977ecb` (1,220 lines), so the mutation table of G3 stands.
- Rocq 9.3.0 and Vampire 5.1.2 are on the Mac Mini (plan item 27), with the same results as on
  the MacBook; the whole triple check was run there again: every one of the 18,055
  certificates as on the MacBook.
- M5: the PyO3 module `aida_kernel` (`make kernel`), a reader of the wrapper's grammar in the
  kernel's reader crate, the switches `ACDC_PARSER` and `ACDC_TYPECHECK_ROUTE` with shadow
  modes, and the benchmarks of PLAN section 8.
- The whole suite with the slow tests, both switches on `shadow`: no mismatch; 548,069 texts
  and 7,838 type checks compared. Only the 10 failures known since G0.
- The type check of the 44,969-node term: 0.58 s on the direct route (the kernel's call
  0.019 s) against 71.9 s by replay; linear growth, 12.3–15.2 µs per node.
- The suite (`make test`'s selection, five runs): 77.2 s with both switches at their
  defaults, 17.5 s on the kernel's routes, 90.1 s with both on shadow (no mismatch in any run).
- What remains of `label` and `evaluate` after M5 is the ADF solver process: about 90 % of
  the time on the two larger IRIS documents.

## 2. The G3 conditions

| Condition | Where | Result |
|---|---|---|
| 1. The reviewer's files | `d5235dc` | the review, `G3-review-checks/` (its 10 logs force-added), 40 certificates (95 in all), `pending/rename-own-unused-name.cert`, both READMEs, plan items 24–27, unchanged |
| 2. Generator | `ad55e3f`, `fb48d58` | (a) the `lj` mutation at each of the four places, counted per place; (b) quantifiers over two names that nothing else takes; (c) four-level statements making a renamed binder's first new name one free in the body. Seeds 500,000–502,999 against all 19 wrong checkers of `hand_mutants.py` (`G4-evidence/generator-mutants/run.log`): the unchanged checker 0 disagreements; `lj-keeps-conclusions-in-t*e` 14, `mutilde-term-keeps-conclusions-lj` 10, `instance-drops-the-other-names` 435, `subst-variant-ignores-the-body` 26 (all 0 at G3) |
| 3. Triple check | `2f253b6` | the output folder resolved to an absolute path; Fellowship's verdict read from its output (an accepted closed term without an export file is "no file exported"); the whole triple check on the Mac Mini (25 min 33 s): every certificate with the same closing, Rocq and Vampire outcome and the same first error as on the MacBook (`G4-evidence/triple-mini/`); the export trial too (179 of 200) |
| 4. `tasks.org` | `8cfcaf7` | M4 `DONE` with the G3 review as the gate's record; M5 `DOING` with conditions 2 and 3, plan item 23 and review section 7 noted |

Plan item 27 (Rocq and Vampire on the Mac Mini): installed after the author confirmed it in
this session, from Homebrew's prebuilt `arm64_tahoe` bottles with auto-update and dependency
upgrades off (`rocq 9.3.0_1`, `ocaml-findlib 1.9.8_6`, `ocaml-zarith 1.14_7`,
`vampire 5.1.2`); OCaml 5.5.2 and gmp unchanged, and a rebuild of Fellowship there still gives
the pinned `d34ee5bd…`. `kernel/tools/prover_check.py` on nine kept certificates: the same 32
results on both machines (`G4-evidence/mini-provers/`); recorded in `kernel/README.md`
(`e82821d`).

## 3. What M5 built

- **`aida-kernel-py`**, the module `aida_kernel` (PyO3 0.30.1, abi3 for Python ≥ 3.11), built
  into the venv by maturin (`make kernel`; `make install` runs it where cargo exists; maturin
  pinned in `requirements-dev.txt`). Functions: `parse_wrapper_tree(text, start)`,
  `check_direct(certificate)`, `check_certificate(certificate)`. Every call runs on a thread
  of its own with a 1 GiB stack while the calling thread has released the interpreter
  (`py.detach`); the answer is built on that thread (`Python::attach`), and the kernel's data
  is dropped there. A thread that ends abnormally is a `RuntimeError`, not a crash; the
  kernel's crates deny `panic`, `unwrap`, `expect` and indexing. PyO3's macros expand to
  unsafe code, so this crate denies `unsafe_code` instead of forbidding it; the checker and
  the reader still forbid it. Plain cargo commands do not build the crate (`default-members`);
  maturin and `--workspace` do.
- **The wrapper's grammar in the kernel's reader** (`aida-elab/src/wrapper.rs`). The reader
  of Fellowship's language could not serve: the wrapper's language keeps `-A` as co-negation
  (`PCoNeg`, which compares and prints differently from `true - A`, the kernel's reading),
  annotates leaves and sites (`x:A`, `?1:A`, `1:A?`), writes commands only `<t||e>`, has the
  unicode spellings, reads `_T_` as a name, and has no `/\`, `\/` or quantifier as an
  operand. So the new reader mirrors Lark's terminals (in the basic lexer's order) and rules,
  reads proof terms in two passes as `parser.rs` does, and returns the wrapper's own tree; it
  interns nothing and nothing it reads reaches the checker. Its nesting limit is the
  reader's (100,000 levels).
- **`core/ac/kernel_tree.py`**: the tagged tuples as the wrapper's objects, without
  recursion; annotation texts made as Lark's transformer makes them (`str` of the
  proposition).
- **`ACDC_PARSER=lark|kernel|shadow`** in `core/ac/syntax.parse` (and so `Prop.parse`,
  `parse_proof_term`), also `--parser` on the command line.
- **`ACDC_TYPECHECK_ROUTE=replay|direct|shadow`** in `core/dc/typecheck.typecheck` (and so
  `typecheck_shared`), also `--typecheck-route`. The direct route writes a certificate: the
  document's logic, its declarations as Fellowship's commands
  (`wrap/debate_session.declaration_command`), the statement as `Argument` starts the replay,
  every command elaborated as the session elaborates what it sends
  (`core/ac/derived.elaborate_command`), and the term the replay would encode, enriched as for
  the replay and written in the kernel's syntax from the tree (`core/ac/kernel_syntax.py`,
  moved from `kernel/tools/`), the commands' formulas from the verbose printing; its author is
  the caller. The kernel checks it (`aida_elab::cert::check_direct`). A refusal is
  `TypeCheckFailed`; the route returns the term it was given (no term is rebuilt), and hands
  over the artifacts "the term sent" and "what the kernel reports".
- **The shadow comparison** (`core/ac/kernel_tree.py`, `tests/conftest.py`): every
  difference is written to `kernel/shadow-mismatches.jsonl` (or `ACDC_SHADOW_LOG`) and fails
  the test that caused it. Section 6 says what it compares.
- Tests: `aida-elab/tests/wrapper.rs` (8), `tests/test_kernel_binding.py` (104: deep terms,
  the wrapper's grammar against Lark, the 95 reviewer certificates).

## 4. Commands run

All on the Mac Mini (Apple M4, macOS 26.1), Fellowship `d34ee5bd…`, except where noted.

| Command | Result |
|---|---|
| `make kernel`; `make kernel-check` (clippy `-D warnings` with the binding, cargo test, the reviewer's certificates, the committed corpus, M3 properties) | all pass; 703: 684 agree, 11 listed divergences, 8 outside |
| `pytest -q -n auto -m "slow or not slow" tests`, `ACDC_PARSER=shadow` | 5,450 passed, the 10 failures of G0; 502,690 texts compared, 0 mismatches (`G4-evidence/shadow-parser/`) |
| the same, both switches on `shadow` | 5,444 passed, 10 failures of G0, 149 skips as the baseline run with both switches at their defaults; 548,069 texts and 7,838 type checks compared, 0 mismatches (`G4-evidence/shadow-both/`) |
| the same again after the direct route writes from the tree (`ac4b442`) | 5,548 passed (the module's own tests included), 10 failures of G0; 542,635 texts and 7,770 type checks, 0 mismatches |
| `pytest tests/test_kernel_binding.py` | 104 passed |
| `bench/kernel-2026-12/m5_bench.py --runs 5` | section 5 |
| `bench/kernel-2026-12/m5_profile.py` on the five IRIS documents | section 5 |
| `make test`'s selection five times per setting (defaults; the kernel's routes; both shadow) | 77.2 s, 17.5 s, 90.1 s (medians); the 10 failures of G0 (12 on the kernel's routes, section 9); no shadow mismatch (`bench/kernel-2026-12/m5/suite-times.jsonl`) |
| `kernel/tools/typecheck_sweep.py --jobs 8` (all 335 tracked scripts) | 4,177 statements of 320 lk scripts: 4,119 accepted by both routes, 58 refused by both, none accepted by one only (section 6a; `bench/kernel-2026-12/m5/typecheck-sweep.jsonl`) |
| `generator_vs_mutants.py`, the triple check, the export trial, `prover_check.py` | section 2 |

## 5. Benchmarks (PLAN section 8, first table)

`bench/kernel-2026-12/REPORT.org`, section M5, with fixtures, configuration and the five
runs. Medians on the Mac Mini:

| Measure | Before (replay) | M5 | Target |
|---|---|---|---|
| Type check of the 44,969-node doubled-chain term (k = 9) | 71.9 s | 0.58 s on the direct route (kernel's call 0.019 s); the benchmark certificate 0.030 s through the module, 0.028 s by the command-line checker | ≤ 1 s in process; ≤ 0.2 s by the command-line checker |
| Growth, k = 4 … 9 | 0.66 → 1.60 ms per node | 12.3 – 15.2 µs per node (median 12.9) | within ±25 % |
| One proof step in the middle of the k = 8 replay | — | not before M7 (the proof-state engine) | ≤ 20 µs |
| 3,200 declarations | — | a direct check with 3,200 declarations in its certificate: 0.002 s (the signature built per call, plan item 23); declaring through the wrapper is M6 | ≤ 1 s |
| `make test` wall time | 77.2 s (defaults) | 17.5 s on the kernel's routes; 90.1 s with both on shadow | reported; no regression |

The replay was measured again on the Mac Mini for this table (the M0 baselines are the
MacBook's). *Load:* the Mac Mini hosts the DIREGA demonstrator, and Spotlight was indexing
after two restarts that day (load average about 6.5 of 10 cores). The routes alternated
within every run and the runs vary little, so the comparisons hold; absolute times are
probably somewhat high. Please reproduce with the Mac Mini otherwise idle.

What remains in `label` and `evaluate` (the IRIS documents of bench/perf-2026-11, read-only
from branch `iris-experiment` at `4f14696`): on the direct route the ADF solver process
(`adf-bdd`) takes 6.3 of 6.8 s for München and 18.5 of 21.0 s for the combined document; the
type check falls from 2.1–3.7 s to 0.19–0.28 s per court document (combined: 9.6 s to 1.6 s),
its rest mostly Lark parsing propositions while the certificate is built; deep copies 0.1–0.5
s.

## 6. The shadow comparison: what it compares, what it does not

Parser (`core/ac/syntax._parse_shadow`): both read the text. If both read it, the trees must
be equal in every class and field (`kernel_tree.shape`: names, annotation texts, site
numbers, enumerations), with no normalisation. If both refuse, nothing more is compared (the
messages differ by design). If one refuses, it is a mismatch. Lark's answer is returned, and
Lark's exception is raised.

Type check (`core/dc/typecheck._typecheck_shadow`): both routes run. Compared: acceptance;
and, where both refuse and Fellowship's message maps to a code (`core/ac/fellowship_codes.py`),
the codes. Not compared: the reason when the replay refuses because it rebuilt another term
("shape": the instructions do not encode the term, a fault of the translation, which the
direct route does not have), or when Fellowship's message has no code; `accepted` against
`accepted strict`; the open sites (the replay's type check does not expose them; the corpus
checks compare sites, M3/M4); the term the replay rebuilds, which the direct route does not
make. A kernel error on the direct route (a certificate it cannot read, an exception) counts
as a refusal and so as a mismatch where the replay accepts.

The shadow modes run the reference first and return its answer, so a test sees the
reference's behaviour; the comparison only adds failures.

## 6a. The statements both routes refuse (gate G4)

The stage-2 evidence of `aida-shared-subarguments` compared two checks on the 215 statements
of the then 47 loadable lk scripts (30 refused by both). `kernel/tools/typecheck_sweep.py`
does the same for the replay and the direct route on every statement of every tracked
script (unfolded as the stage-2 sweep did, one script per process, 300 s each): 4,177
statements of 320 lk scripts (6 scripts in lj, 7 without a statement, 2 over the time limit).

| Replay | Direct | Statements |
|---|---|---|
| accepted | accepted | 4,119 |
| refused `Undefined` | refused `Undefined` | 34 |
| refused `Hyp_ccl_match` | refused `Hyp_ccl_match` | 3 |
| refused, no code (*) | refused `Referent_sort` (the statement not read) | 21 |
| accepted by one route only | | 0 |

(*) All 21 are statements of `tests/discourse/` scripts with a discourse referent; the sweep,
like the stage-2 sweep, passes no referent environment, so the referent's sort cannot be
inferred. Fellowship then does not open the theorem, and the wrapper reports only that a
step found no theorem open, so Fellowship's own message, and a code, is not seen; the kernel
refuses the same statement with `Referent_sort`. Same cause, the replay's reason hidden.

## 7. Deep terms and the module (plan item 23; gate G4)

- A 100,000-node chain of each shape (λ, cut, first-order λ) through `check_direct`: refused
  with "text nested less deeply" (the reader's limit of 100,000 levels, about three per node,
  SPEC Part C) on the module's thread; the interpreter goes on.
- The deepest such chains the reader admits (30,000 nodes): checked, accepted strict, on the
  module's thread: the checker, substitution and the release of the term recurse once per
  level there.
- A 50,000-binder proof term becomes the wrapper's objects without recursion.
- Text nested 200,000 deep in the wrapper's grammar: refused, no crash.
- No new dependency in `aida-kernel`; the module depends on PyO3 (and its build
  dependencies: `heck`, `libc`, `once_cell`, `portable-atomic`, `proc-macro2`,
  `pyo3-build-config`, `pyo3-ffi`, `pyo3-macros`, `pyo3-macros-backend`, `quote`, `syn`,
  `target-lexicon`, `unicode-ident`).

## 8. The reviewer's certificates through the module

All 95 certificates of `kernel/tests/adversarial/terms/` give the same report through
`aida_kernel.check_certificate` as through `aida-kernel check`
(`tests/test_kernel_binding.py`); the table of verdicts is `G4-evidence/adversarial-terms.md`.

## 9. Deviations from the plan, with reasons

- **A second reader in `aida-elab`** for the wrapper's grammar, not the reader of Fellowship's
  language: section 3 (the two languages differ, and the wrapper's objects must come back
  exactly).
- **The spelling fallback** the plan names (`SharedDebate.spelling_clashes`, to be switched
  off on the direct route) does not exist on this branch or on `main`; nothing to switch off.
- **The direct route builds the signature on every call** (from the document's
  declarations), as plan item 23 anticipates; persistent environments are M6.
- **Options and session parameter**: `--typecheck-route` and `--parser` on the command line;
  a parameter of a session created through the service comes with the backend switch (M7),
  since the routes are read per call from the environment.
- **Under the kernel's routes (not shadow) two tests fail**: `test_site_names.py::TestGrammar::test_no_other_name`
  expects Lark's message (it matches the terminal name `REFNAME`; the kernel refuses the same
  text with its own message), and `test_pipeline_logging.py::TestArtifactsAreReported::test_every_phase_hands_over_its_artifact`
  expects the replay's artifact "Fellowship rebuilt", which the direct route has no term for.
  The milestone's criterion is the shadow run.

## 10. Open questions for the author

1. Plan items 21, 22, 24, 25 (G3 review section 3): undecided; the kernel is unchanged for
   them and the pending certificates are not in the tests.
2. `kernel/HANDOFF.md`: the reviewer recommends committing it as
   `kernel/reviews/HANDOFF-M3.md`.
3. `cargo-mutants` on the Mac Mini was a temporary copy and is gone (the Mac Mini restarted);
   the next mutation run (when `aida-kernel` changes) needs it installed again.

## 11. For the reviewer

- Benchmark table: `bench/kernel-2026-12/m5_bench.py OUT --runs 5` on the Mac Mini
  (`ACDC_FSP` the pinned build); the IRIS profile: `m5_profile.py OUT DOC…`.
- The module: `kernel/crates/aida-kernel-py/src/lib.rs` (`on_deep_stack`: detach, the
  thread, join).
- The comparator: `core/ac/syntax._parse_shadow`, `core/ac/kernel_tree.shape`,
  `core/dc/typecheck._typecheck_shadow` and `_reason`.
- The direct route on the statements both routes refuse: `kernel/tools/typecheck_sweep.py`
  (`bench/kernel-2026-12/m5/typecheck-sweep.jsonl`, section 6a).
