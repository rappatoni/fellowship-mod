# Gate G0 — review packet (M0: worktree, reference Fellowship, golden corpus, baselines)

AI-written by Claude Opus 5.5 (the implementing model), 2026-12-06, for the review by
Fable that `kernel/PLAN.md` section 9 prescribes. Opus does not write or edit review files;
the review goes to `kernel/reviews/G0-review.md`.

## 1. Commit range

- Base: `main` at `49b8963` ("Default every command to the unfolded term; …").
- M0: commit `4709883` on `kernel-rewrite`; this packet is the commit after it.
- Worktree `../fellowship-mod-kernel` with its own venv (uv, CPython 3.12.12) and its own
  Fellowship build. Nothing merged or pushed.

## 2. What was built

1. **Worktree, plan, tasks.** `git worktree add ../fellowship-mod-kernel -b kernel-rewrite main`;
   `kernel/PLAN.md` is the plan copied unchanged. `tasks.org` has the parent
   `aida-kernel-rewrite` (NEXT) and one task per milestone (`aida-kernel-ground-truth` DOING,
   the rest BACKLOG with `BLOCKED_BY`), each with the OUTCOME and VERIFY of PLAN section 9,
   under "Performance and architecture".

2. **Reference Fellowship** (`wrap/fellowship/`):
   - `core-pathcopy.patch` applied to `core.ml` as it was (its "EXPERIMENT" comment replaced
     by an "AIDA modification" comment); closes `aida-fsp-instantiate-path-copying`.
   - `Makefile`: the default target builds native code when `ocamlopt` is found and bytecode,
     with a message, otherwise; closes `aida-fsp-native-build` (README says which build).
   - `interpreter.ml`: with `FSP_EXPORT_BATCH=1`, `checkout coq` / `checkout proof term coq`
     write the `.v` file, keep it, and return, without `xterm` or `coqtop` (decision 4). No
     other OCaml change; the proof-checking code is untouched.
   - `fsp`: Mach-O arm64, native, OCaml 5.5.2 (Homebrew), **SHA-256
     `fd2f50b4113d93661c4e84deb5b9be303c869e234523d54eb24c746db8bd03e1`**. The binary is
     tracked in git, as the bytecode build was (`d330a75e…`, the build on `main`).

3. **Session and backend** (no change of behaviour):
   - `wrap/backends/fellowship.py`: `FellowshipBackend` — starting the process, one write
     per command or batch, waiting for the reply with `ACDC_TIMEOUT`/`ACDC_GRACE`, giving the
     process up (`lost`), closing it, and reading a reply's machine payload into the state
     dictionary (`state_of`, `state_from_sexp`). Moved, not rewritten: the code is the old
     code of `wrap/prover.py` with `self.prover` renamed `self.process`, and two additions —
     the timeout of a command sent with `allow_incomplete` is raised as `IncompleteReply`
     (the session builds the same `_need_more_input` state from it as before), and
     `state_of` hands each state to the recorder when there is one.
   - `wrap/backends/base.py`: `ProverError`, `MachinePayloadError` (re-exported by
     `wrap/prover.py`, so every import keeps working; the class identity is one).
   - `wrap/prover.py` keeps the session: elaboration of derived connectives, the logic
     head, warnings/notes/refusals, declarations taken over, names, the document. It gains
     `backend` (constructor argument, default `FellowshipBackend`), and `prover` and `lost`
     become properties reading the backend. No `ACDC_BACKEND` switch yet: there is one backend.
   - Tests changed because they reached internals that moved (nothing about what they
     assert): `tests/test_argument_batch_replay.py` (patch `_spawn` where it now lives; a
     fake backend around the fake process), `tests/test_fo_payload.py` (`state_from_payload`
     instead of `ProverWrapper._from_machine_payload`); and the benchmark script
     `bench/perf-2026-11/scripts/replay_scale.py` (`self.backend._reply()`).

4. **Recorder** (`wrap/backends/record.py`, on with `ACDC_RECORD=DIR`, off by default):
   watches every command a Fellowship backend executes and appends to `DIR/raw/<pid>-<n>.jsonl`
   one record per *proof attempt* (from an accepted `theorem`/`antitheorem` to the `qed.`,
   `discard theorem.`, `discard all.` or process end that ends it: the logic and the
   environment in force as commands — declarations, denials, and earlier proved statements as
   `declare`/`deny` — the statement, every command with the state Fellowship returned, the
   last full state before the end, and the term the wrapper sent if it sent one) and one per
   refused top-level command. Two one-line hooks tell it the term being replayed:
   `core/dc/typecheck.py` (type check) and `core/dc/argument.py` (a term given to be
   registered); both are no-ops unless recording. `tests/test_recorder.py`: 3 tests.

5. **Corpus tools** (`kernel/tools/`) and `make kernel-corpus`:
   `record_scripts.py` (every tracked `.fspy` with the recorder on), `build_corpus.py`
   (deduplicated certificates, step traces, index, `COVERAGE.org`; streams gigabytes of raw
   data), `curate_corpus.py` (the committed ≤ 5 MB subset), `replay_cert.py` (replays
   certificates through `fsp` and compares with what was recorded), `export_trial.py`,
   `compare_junit.py` (per-test outcomes of two runs). `bench/kernel-2026-12/run_baselines.py`.
   Documentation: `kernel/README.md`, `wrap/README.md` (backends, recorder), `README.md`
   (which build `make -C wrap/fellowship` makes).

**Certificate format (M0).** A certificate is a Fellowship script: logic, environment,
statement, every command sent, and the closing command, with Fellowship's answers in
single-line comments (`expected-term`, `expected-site`, `refused`, `sent-term`,
`sent-term-explicit` — the wrapper's term with every cut's formula). It replays with
`fsp -ascii -c FILE`. SPEC Part E (M1) fixes the format the kernel reads; the step traces
and the index carry everything needed to convert.

## 3. Commands run and their results

All suite runs: `pytest -q -n auto -m "slow or not slow" tests` (= `make test-all`), 6 cores.

| # | What | Command (abridged) | Result |
|---|---|---|---|
| 1 | Suite, `main`'s code, `main`'s bytecode `fsp` (`d330a75e…`) | `ACDC_FSP=<copy of HEAD's fsp> pytest …` | 5310 passed, **10 failed**, 105 skipped, 4 xfailed; 269 s |
| 2 | Same, repeated (before noticing `ACDC_FSP`, see 6.1) | `pytest …` | identical per test to 1; 279 s |
| 3 | Suite after the backend split, same bytecode `fsp` | `pytest …` | **identical per test to 2** (`compare_junit.py`: 0 differ); 278 s |
| 4 | Suite after the split, **native reference build** | `ACDC_FSP=$PWD/wrap/fellowship/fsp pytest …` | 5313 passed, 10 failed, 105 skipped, 4 xfailed; 248 s. Against 3: the 3 new recorder tests only (absent → passed) |
| 5 | Recording run of the suite | `ACDC_RECORD=… ACDC_FSP=… FSP_BATCH_REPLAY=0 FSP_QUIET_REPLAY=0 pytest …` | against 4: 1 differs — `test_argument_execute_preserves_final_next_error_special_case`, which asserts the default quiet replay path and unsets `FSP_BATCH_REPLAY` but not `FSP_QUIET_REPLAY` (an environment premise, not behaviour); 534 s |
| 6 | Recording of all tracked scripts | `kernel/tools/record_scripts.py DIR --jobs 7` | 335 scripts, all exit 0; 40 s |
| 7 | Corpus | `build_corpus.py`, `curate_corpus.py` | 14,349 attempts → **4,415 distinct**; 118 refused top-level commands → 62 distinct; subset 390 attempts, 4,999,225 bytes, all 127 feature combinations |
| 8 | Every certificate replayed through `fsp` | `replay_cert.py --jobs 6 --all kernel/corpus-full` | **4,415 of 4,415 replay as recorded** (term, sites, refusal at the recorded step, `qed` defines) |
| 9 | Export trial | `export_trial.py kernel/corpus-full … --count 200 --seed 1` | 17 / 200 compile as exported; **162 / 200** with the candidate header fix (section 5) |
| 10 | Baselines | `run_baselines.py --runs 5` | section 6 |
| 11 | Focused tests during the work | `pytest tests/test_argument_batch_replay.py tests/test_fo_payload.py tests/test_prover_timeout.py tests/test_debate_session.py tests/test_sessions.py tests/test_service.py tests/test_interactive_mode.py tests/test_syntax.py tests/test_recorder.py` | all pass |
| 12 | Lint of the new code | `ruff check --select F wrap/backends kernel/tools …` | clean (one pre-existing unused import in `wrap/prover.py`) |

The 10 failures of runs 1–5 are on `main` already, with either build, and do not involve
Fellowship: `tests/minicourse/test_evaluation_course.py` (6), `test_sharing_course.py` (1),
`tests/test_unfold_exposure.py` (3) expect a negation wrapper (`μ'H1:~R.<H1||x*_F_>`) the
unfolder no longer produces after the derived-negation commits. Not touched.

Raw logs and JUnit files of runs 1–5 are in the session's scratch directory, not committed.

## 4. Corpus and coverage

`kernel/corpus/` (committed subset) and `kernel/corpus-full/` (not tracked; `make
kernel-corpus` regenerates it in about 10 minutes, 1.8 GB raw). 2,036 distinct attempts
first came from tests, 2,379 from scripts. Full table: `kernel/corpus/COVERAGE-full.org`.

| fragment | logic | side | accepted | proved (qed) | refused step | rejected term |
|---|---|---|---|---|---|---|
| propositional | lk | proof | 2247 | 208 | 16 | 5 |
| propositional | lk | refutation | 1156 | 82 | — | — |
| propositional | lk minimal | proof | — | — | 2 | — |
| propositional | lj | proof | 7 | 2 | — | — |
| propositional | lj | refutation | 4 | — | — | — |
| first-order | lk | proof | 473 | 34 | 50 | 1 |
| first-order | lk | refutation | 101 | 14 | 5 | — |
| first-order | lk minimal | proof | 1 | — | — | — |
| first-order | lj minimal | proof | — | 7 | — | — |

Features: discourse referents 293; obligations 2,660; delegations 2,321; both kinds 974;
affine binders 1,553; denials in the environment or `moxia` steps 2,538; term sent by the
wrapper 1,850 (type checks 1,647, registered terms 203). Steps: `cut` 28,350, `axiom`
15,579, `moxia` 13,196, `elim` 8,423, `next` 7,403, `by default` 3,095, `qed` 349, `prev`
225. Refused top-level commands (62 distinct): 45 steps with no theorem open, 7 undefined
symbols or non-sorts, 6 parse errors, 4 referent refusals.

**Gaps the generators of M3/M4 must fill** (every fragment of PLAN 6 has certificates,
but these thinly):
- `lj`: 13 propositional attempts, none first-order except 7 minimal proved ones; no `lj`
  first-order refutation; no `lj` attempt with a refused step.
- minimal: 10 attempts in all; no accepted propositional minimal attempt; `_F_` refused in
  minimal logic never occurs.
- rejected terms: 6 (ill-typed terms are rare in the suite); of the 73 refused steps, 60
  are the harmless trailing `next` ("There is only one goal, impossible to switch").
- no shape mismatch of the type check occurs; no `idtac` step occurs (the wrapper drops
  them since `cda1a7a`).
- capture and freshness: no certificate is known to exercise the capture bug of
  tasks.org:3165 (PLAN 6.5 leaves those to Fable's adversarial suite).

**Suggested certificates for the 20 spot replays** (from `kernel/corpus/`; replay by hand
with `FSP_MACHINE=0 wrap/fellowship/fsp -ascii -c kernel/corpus/certs/<id>.fsp`):

| id | why | side | logic | fragment | outcome | first recorded by |
|---|---|---|---|---|---|---|
| c91f3e2d94d9931a | refused step | proof | lk | prop. | refused-step | tests/test_affine_elim.py |
| 1a23f6b380cf94b1 | refused step | proof | lk | prop. | refused-step | tests/test_syntax.py |
| ddbdf7eb200027f8 | refused step | proof | lk | prop. | refused-step | tests/test_affine_cut.py |
| 6ab04fc0a3ae0e2f | rejected term | proof | lk | f.o. | rejected-term | tests/test_discourse_referents.py |
| 395222c3e1638bf2 | rejected term | proof | lk | prop. | rejected-term | tests/test_hammer.py |
| b02398e438db28ff | antitheorem, qed | refutation | lk | prop. | proved | tests/test_extends.py |
| 84c2a72d16ef4065 | antitheorem, qed | refutation | lk | f.o. | proved | eval/literature4/lif_a1.fspy |
| 8315a2a09f08d27b | first-order, qed | refutation | lk | f.o. | proved | tests/discourse/peirce_fo_closed_counter.fspy |
| 0625426521e9a465 | referents | proof | lk | f.o. | accepted | tests/test_adequacy.py |
| ff60d7df5726fbd6 | referents | refutation | lk | f.o. | refused-step | tests/discourse/counter_instance.fspy |
| 0998ac9f2a7cbf2c | lj | proof | lj | prop. | accepted | tests/test_document.py |
| eef459596dd00cb1 | lj minimal | proof | lj minimal | f.o. | proved | tests/test_fo_instructions.py |
| f5513c8674f9c059 | minimal | proof | lj minimal | f.o. | proved | lib/fol.fspy |
| 39235ec9fd4e9a90 | both kinds of site | refutation | lk | prop. | accepted | eval/tweety/aspic_random_05.fspy |
| d5ff6cb2a1b600cb | both kinds of site | refutation | lk | prop. | accepted | eval/tweety/hand/deductive_kb.fspy |
| 20349efe9db1e93f | affine binder | proof | lk | prop. | accepted | tests/tableaux/modus_ponens.fspy |
| e8e325c43696b87c | affine binder | refutation | lk | f.o. | accepted | tests/test_adequacy.py |
| e3702a9dd6bc411b | type-check replay | proof | lk | f.o. | accepted | tests/test_adequacy.py |
| 71315b0393a25c67 | type-check replay | proof | lk | f.o. | accepted | tests/test_adequacy.py |
| a0ef103823fbfdc3 | registered term | proof | lk | prop. | accepted | tests/test_debate_session.py |

## 5. Export trial (Rocq 9.3.0)

`kernel/reviews/G0-export-trial/REPORT.org` and `results.jsonl`. 200 accepted certificates,
round robin over side × sites × linearity × fragment × logic, seed 1. Pipeline of PLAN 7 in
the driver: fresh `fsp -o PREFIX` with `FSP_EXPORT_BATCH=1`; environment; closing — each open
site a declared axiom stating its sequent (visible hypotheses as premises, first-order
variables quantified, the site's conclusions left out, which only strengthens the axiom;
a refutation site `… -> A -> false`, applied with `_F_`), referents
declared as constants (`?x` → `ref_q_x`), a refutation of `P` rewritten as a proof of
`P -> false` (`λthesis:P.μk:false.c`); the closed term through the wrapper's instruction
generator; `qed.`; `checkout proof term coq.`; `rocq compile`.

| Outcome | Certificates |
|---|---|
| compile as exported | 17, all `lj`; **no `lk` file compiles: each fails on line 2** |
| compile with the candidate header fix | **162** |
| stopped before Rocq | 1 (`b7121d85d8e27d52`: "This is not trivial" during the replay of the closed term — closing or translation, not analysed) |

Failure classes with the header fix (37):

| Class | Certificates | Where |
|---|---|---|
| A refutation exported with a term of another type where `False` is expected | 15 | refutations, 11 first-order, 4 propositional, linear; the translation treats a conclusion leaf as the current goal (`Concl id -> t`, "we assume to be intuitionistic") and co-abstraction under `-` (Fellowship's own TODO 0 and 2) |
| Other type mismatch | 14 | all first-order (11 proofs, 3 refutations; 8 non-linear) |
| `ex_intro` applied to 2 arguments in a pattern (Rocq wants 3) | 5 | first-order existential destructor |
| `match … with end` on a term not known to be empty | 3 | `_F_` after the excluded-middle rewriting, first-order non-linear |

Exporter issues found, with their scope:
1. **Header** (fatal in Rocq 9): `Implicit Arguments classic [P].` is no longer syntax; the
   candidate fix `Arguments classic {P}.` — one line of `interpreter.ml`. Every classical file.
2. `Proof term.` is deprecated (a warning only).
3. `ex_intro` patterns need a placeholder for the predicate (`ex_intro _ x h`).
4. Refutations and co-abstraction (the 15 above).
5. First-order type mismatches (14), not analysed further.

With fix 1 alone, every propositional proof of the sample compiles (linear and non-linear,
with and without sites, lk and lj).

## 6. Baselines

`bench/kernel-2026-12/baselines-m0.org` (summary) and `baselines-m0.jsonl` (every run);
`run_baselines.py --runs 5` and `snapshot_k8.py --runs 5`, each run a fresh process, on this
machine: Apple A18 Pro, 6 cores, 8 GB, macOS (Darwin 27.0.0), Python 3.12.12, pexpect 4.9.0,
lark 1.3.1, reference `fsp` `fd2f50b4…` (two clean rebuilds in other directories give the same
SHA-256). Median (minimum – maximum) of five runs. Equivalence: every replay passes the type
check, and node and step counts are identical across runs.

The rows of PLAN section 8, "today" re-measured on the reference build:

| Measure | PLAN's "today" | Reference build, wrapper defaults | Reference build, `PX_FIX=1` |
|---|---|---|---|
| Type check of the 44,969-node term (k = 9) | 331 s shipped, 57 s with prototype fixes | 128.5 s (121.3 – 177.4) | 61.9 s (57.2 – 63.1) |
| of which Fellowship (quiet replay + snapshot) | | 80.4 s | 18.1 s |
| of which the parse of the returned term | | 32.9 s | 32.0 s |
| Growth, k = 4 … 9, total per node | superlinear | 0.92 → 2.86 ms/node | 0.89 → 1.38 ms/node |
| One proof step, start / middle of the k = 8 replay | 302 – 636 µs | 330 / 351 µs | 329 / 353 µs |
| Final full snapshot of the k = 8 replay (8.2 MB) | 17 s shipped; 1.4 s native + pexpect fix | 12.6 s (12.1 – 13.5) | 0.93 s (0.92 – 1.00) |
| `make test` (= `pytest -q -n auto tests`) | 1:15 (6 cores) | 159.6 s (143.8 – 227.7), 6 cores | — |
| 3,200 declarations | 89.6 s | not measured in M0 (not in M0's list) | — |

Readings: path copying makes the per-step round trip flat (330 → 351 µs between the start and
the middle at k = 8, against 302 → 636 µs before). With the wrapper's defaults the largest
remaining costs are pexpect's quadratic read of the final snapshot and the Earley parse of the
returned term; with `PX_FIX` the parse is half of the total. `make test` takes about twice the
1:15 the plan quotes, with the same 10 failures; the plan's figure predates the current suite
(5,079 tests in the default selection). One run of k = 7 was an outlier (100.9 s against a
median of 14.0 s); the medians are unaffected.

## 7. Decision 10 and the wording inventory

**Steps not ported** (`focus`, `elim … in`, `contraction`, `weaken`, `;` tacticals, `undo`,
`help`, `checkout`, `export`): none occurs in any `.fspy` script, in any test, or in the
wrapper's code (searched in all tracked `.fspy`, `tests/**/*.py`, `core/`, `wrap/`, `pres/`).
They occur only in raw Fellowship scripts that nothing runs: `tests/stash.fsp`,
`tests/test_1.fsp` … `test_5.fsp`, `tests/test_fo_1.fsp` (`focus`, `elim in`, `contraction`,
`;`, `checkout`, `export`). Two tests run raw `.fsp` files through `fsp` directly
(`tests/minicourse/test_superdeduction_course.py`, `tests/test_affine_cut.py`); they use none
of these steps, but they start `fsp` themselves, which matters for M7's "no `fsp` started".
A user can still type any of them in the REPL (Fellowship's commands pass through); that is
the user-visible change decision 10 accepts.

**Tests that pin Fellowship's wording or goal display**: `kernel/reviews/G0-wording-inventory.txt`
— 10 test files, 24 lines with Fellowship's wording (e.g. `tests/test_syntax.py`: "1 goal yet
to prove!", "Where is the goal ?", "Nothing to elim.", "is a proposition, not a sort.";
`tests/test_discourse_referents.py`: the referent refusals; `tests/test_sessions.py`: "Symbol
Bird undefined"), 4 reading `_ui`. Static scan; the shadow runs will find the rest.

## 8. Deviations from the plan, with reasons

1. **Recording configuration.** The corpus is recorded with `FSP_BATCH_REPLAY=0
   FSP_QUIET_REPLAY=0`: every command is sent alone and every step's full state is recorded.
   With quiet replay off but batching on, the wrapper writes several commands in one block,
   and Fellowship never answers the second (finding 9.2), so that combination cannot be used;
   the default (quiet) replay records steps without goals.
2. **Certificate format**: the M0 recording format above (a Fellowship script with comments),
   not yet the kernel's input format, which SPEC Part E fixes in M1.
3. **Hand replays use compile mode** (`fsp -c`): `fsp < FILE` reads only the first command
   (the toplevel discards buffered input), so a certificate cannot be piped.
4. **The export trial's closing and refutation rewriting are a prototype inside
   `kernel/tools/export_trial.py`**, not yet `wrap/audit/close.py` (M8). It also measures one
   candidate exporter fix on a copy of each file, to inform the decision of this gate; the
   exporter itself is unchanged apart from the batch output.
5. **Three tests edited** (section 2.3), because what they patched moved.
6. **Corpus subset**: 390 attempts fit in 5 MB, chosen as all rejections first, then the
   smallest attempts of each of the 127 feature combinations in turn; committed step traces
   keep each step's term as its hash (Fellowship's MD5 of the printed term), the full corpus
   has the text.

## 9. Findings outside the plan (on `main` too)

1. **`ACDC_FSP` in `~/.zshenv`** points at `../fellowship-mod/wrap/fellowship/fsp`: every
   `acdc` and test run in any worktree uses `main`'s binary unless told otherwise. My first
   runs did (runs 1–3 above therefore compare code on the same bytecode build, which is what
   they claim). The corpus tools, the baselines and the export trial now pin this checkout's
   `fsp`. The author may want `make test` to do the same per worktree.
2. **A batch of two or more commands hangs over pipes** (`ProverWrapper.send_commands`):
   Fellowship executes the first and drops the rest of the block; the wrapper waits
   `ACDC_TIMEOUT + ACDC_GRACE` and loses the session. Reproduced on `main`. Reached only with
   `FSP_QUIET_REPLAY=0` and batching on; the default path sends one command at a time. A
   candidate for a task (or for removal of the batch path); not fixed in M0.
3. The 10 failing tests on `main` (section 3).

## 10. Open questions for the review

1. **Scope of exporter fixes** (decided at G0 with the author): the header line (1 line,
   makes 145 more of the sample compile); `ex_intro` patterns (small); refutations and
   co-abstraction (the translation of contexts — larger); first-order mismatches (unknown).
   Or: Rocq checks proofs only (refutations through `P -> false` where they compile), the
   other classes left to the Fellowship and Vampire checks.
2. Should `tasks.org` get a task for finding 9.2 (the batch hang), and should `make test`
   pin the worktree's `fsp` (finding 9.1)?
3. The 10 failing tests on `main`: left as they are on this branch (they will show in every
   comparison as the same 10)?
4. The certificate format of SPEC Part E: keep the Fellowship-script form (replayable by
   `fsp -c`) and add explicit-term lines, or a separate format with the script kept as an
   attachment?
5. **Machine for benchmarks.** The author offered a faster Mac Mini on the local network for
   heavy work. The baselines above were measured on the MacBook (A18 Pro, 8 GB). If M5's kernel
   benchmarks and later suite runs move to the Mac Mini, the baselines are re-measured there
   (`run_baselines.py`, `snapshot_k8.py`), so that every comparison of PLAN section 8 is made
   on one machine.

## 11. Changes to DIVERGENCES

None: `kernel/DIVERGENCES.org` is created in M1.
