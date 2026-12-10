# G5 review packet — environment, proof steps and command backends

Implementer's submission, 2026-12-08. G5 awaits independent review. The M6–M7 changes are in `3381953..d8bfc95` on `kernel-rewrite`. M6 is recorded in `33b4d74`, `5f5533d` and `059e525`. M7 is in `b919800`, `af9f887`, `d4283c2`, `c5cc3ca` and `d8bfc95`. Commands and raw results below refer to [the M7 evidence](G5-evidence/m7/); timing rows are in [the benchmark report](../../bench/kernel-2026-12/REPORT.org).

All 335 CLI scripts matched the reference, with zero attempted Fellowship starts in the separate kernel-only sweep. Kernel, shadow and Fellowship had the same ten baseline failures. There was no unexplained difference in either corpus replay or the 5,000 random sequences. The median k = 8 step was 16.17 µs (target 20 µs), and 3,200 declarations took 0.190 s through the kernel wrapper (target 1 s). The two differential sweeps timed out on two scripts. The remaining implementation deviations and the requested author decisions are listed below.

## What the reviewer should reproduce

1. Read `crates/aida-proofstate/src/state.rs` against SPEC Part B. `step` replaces a focused goal with the rule's ordered subgoals. `switched` changes the focus, and `body` assembles the goal fillings. Check both sides, the quantifier conditions, binder freshness and D-19's marks. The Rust session exposes these operations to the Python wrapper as command requests (SPEC E.5).
2. Inspect `Session::qed` in `crates/aida-proofstate/src/session.rs`. Both proof and refutation go through `check_statement` in the session's current environment. An error, remaining sites or statement referents prevent entry. In `qed_stores_nothing_the_checker_refuses` a wrong filling closes a goal for B with a hypothesis for A. The checker refuses, the name stays out of the environment, and a subsequent valid proof registers. The reviewer should also inject an independent wrong step.
3. Build the module and CLI in that order. Run the entire kernel suite and compare the failing node IDs with Fellowship. The pytest fixture counts Fellowship starts in each test process; explicitly Fellowship-marked tests use the reference backend. The script sweep separately exercises the CLI in fresh processes.
4. Check SPEC Part D against `aida-elab/src/messages.rs`, the step errors and `Session::request`. Compare normal and quiet replies, including a parse error after an earlier refusal. `parse-probe.log` records the pinned reference replies. D-09 covers primitive rules for conjunction, disjunction and negation. D-10 covers omitted tactics/instructions under decision 10. D-22 records denial ordering and D-23 records differences in human goal display.

## Build and verification

The machine was an Apple M4 Mac Mini, macOS 26.1, CPython 3.12.12. The reference Fellowship SHA-256 is `d34ee5bdeffa3addbc31092df06ab1d00793689c7428167eb911d26bd29fea67`. Both build stamps and the worktree source hash are `88cd068898f215c67095502fe304cb270d4afccb4d2ee5dd584da27bf9622fc7`. Artifact hashes and tool versions are in `machine.log`. `make kernel` installed the module; `make kernel-check` ran clippy, Rust tests, the release CLI, adversarial certificates and the committed corpus. The source stamp now cleans the proof-state crate too and preserves both artifacts across builds of the same sources. Cargo.lock includes the new workspace dependency.

| Command or fixture | Result |
|---|---|
| `ACDC_BACKEND=kernel make -o install test-all` | 10 failed, 5683 passed, 143 skipped, 4 xfailed. Same ten failing test IDs as G4. |
| `ACDC_BACKEND=shadow make -o install test-all` | 10 failed, 5683 passed, 143 skipped, 4 xfailed. Same ten failing test IDs as G4. |
| `ACDC_BACKEND=fellowship make -o install test-all` | 10 failed, 5683 passed, 143 skipped, 4 xfailed. Same ten failing test IDs as G4. |
| Shadow counters | backend: same = 364,932, environment: same = 6,491 |
| `make -o install test-perf` | 18 passed, 5822 deselected in 2.91s |
| `replay_engine.py` replay-committed | 703 traces: {'same': 677, 'D-09': 11, 'D-19': 6, 'D-16/D-21': 3, 'D-15': 3, 'unrecorded': 1, 'D-18': 1, 'D-20': 1} |
| `replay_engine.py` replay-full | 18067 traces: {'same': 18033, 'D-09': 11, 'D-19': 8, 'D-20': 4, 'D-18': 4, 'D-16/D-21': 3, 'D-15': 3, 'unrecorded': 1} |
| `random_steps.py --seeds 0:5000` | seeds 0:5000, 171045 states compared: {'D-19 (continued)': 3962, 'same': 3468, 'D-18': 1411, 'D-16/D-21': 63, 'D-15': 58} |
| `script_sweep.py --jobs 6` | 335 of 335 with matching exit status and normalized stdout. 0 stderr differences. Exit pairs {(0, 0): 335}. |
| All tracked scripts on shadow | 335 scripts; 335 successful exits |
| `typecheck_sweep.py --jobs 8` | 335 scripts; 326 with statements (lj, lj minimal, lk, lk minimal); 4183 statements: 4156 accepted by both, 27 refused by both (27 with the same code), 0 differ |
| `module_checks.py` | 87 normal exits; 0 crash(es) |
| `adversarial_table.py` | 98 certificates, 98 with the same report through the module and the tool |

The fresh evidence runs used the existing installation. `run-g5.zsh` gives the primary commands and `jobs.log` records their exit statuses. Its initial step timings sampled the retained term after discard. The reported timings are the later run of `m7_bench.py live/step-timings.jsonl --runs 5` from a fresh fixture directory, independently compared with pinned Fellowship before discard. Five k = 8 runs matched all 1,021 live sites. The suite medians were 66.9 s (kernel) and 78.9 s (Fellowship). All 335 kernel CLI runs also exited successfully with a fail-on-start executable as the configured Fellowship (`no-fsp.py`, `no-fsp.log`). The complete failure lists and five timing outcomes per backend are in `suite-results.json`. The Mini and worktree matched on 2,869 checksum entries across the implementation, tests, scripts, reviewer fixtures and committed corpus. The unrecorded trace ends when Fellowship exits (D-07). The full JSONL outputs are compressed without changing their rows.

### Wrong terms and shadow coverage

The same shadow backend, parser and type-check route were used for the suite and `route_mutants.py --lk-in-lj`. The sweep includes original LJ inputs and reruns LK argument scripts in LJ. See `routes.summary.txt` for the acceptance asymmetries, refusal-code pairs, named examples and any timeouts.

328 scripts; 4580 unchanged terms (4529 accepted by both, 0 by one only); 103016 changed terms

| logic | source | changed terms | both accept | both refuse | replay refuses, kernel accepts | replay accepts, kernel refuses |
|---|---|---|---|---|---|---|
| lj | argument | 536 | 70 | 437 | 0 | 29 |
| lj | argument (lk script run in lj) | 34132 | 5787 | 25594 | 2 | 2749 |
| lj | statement | 37 | 9 | 27 | 0 | 1 |
| lj minimal | argument | 1668 | 166 | 1459 | 0 | 43 |
| lj minimal | statement | 7 | 2 | 4 | 0 | 1 |
| lk | statement | 66629 | 18882 | 47288 | 5 | 454 |
| lk minimal | statement | 7 | 2 | 4 | 0 | 1 |

The changed-term sweep reproduced the same seven replay-shape refusals accepted by direct checking as G4, with sites agreeing in all seven. All 335 tracked scripts were submitted. Seven yielded no statements in the type-check sweep. `eval/tweety/af/_dung_ex3_apx.fspy` and `eval/tweety/aspic_random_02.fspy` hit both the 300-second statement-sweep and 900-second mutation-sweep limits. Their CLI comparisons completed. The table counts only emitted rows.

Fresh evidence directory checked after the runs.
No mismatch log exists.

All four hand-made wrong checkers were caught; the unchanged checker passed. The script and results are in `hand32.py` and `hand32.log`. To repeat, copy `kernel/{Cargo.toml,Cargo.lock,crates,tests,corpus}` into a fresh scratch tree with the same layout and run the script from that copy's `kernel/` directory. Run `shadow-scripts.py EVIDENCE_DIR` and `no-fsp.py EVIDENCE_DIR` from the checkout with `PYTHONPATH=$PWD` and the worktree Fellowship configured for the reference run.

## G4 carry-forward

[G4 conditions](G4-conditions.md) §2 maps all seven conditions to commits, code and evidence. [The independent reading](G4-conditions-review.md) accepted them. G5 repeats the module checks, the 98 certificates, the script-level type-check sweep including LJ, and the changed-term comparisons. The checker has no source changes since those conditions. The last cargo-mutants run (174 total, 133 caught, 0 missed, 38 unviable and 3 timeouts) and the four hand-made mutants are recorded together in [G4 conditions](G4-conditions/README.md).

- Item 31(a–d). The direct route refuses a site without a proposition. Function-argument sort brackets are fixed on this branch. G4 recorded cargo-mutants 27.1.0 on the Mini. The eight-worker discrepancy remains open.
- Item 32(a–c,e). D-20 refuses quantification rules over propositions or sorts. D-21 avoids the quantifier's own binder names during renaming. The statement-wrapper and fragment annotations stand. The prior temporary HANDOFF is outside the tracked sources.
- Item 32(f). The explicit printer is used for engine payloads. Replay checks the term hash at comparable states. The accepted affine-binder wording is in the message table. Item 32(d), the Rocq exporter and reference repinning, is due by M8.
- M6 environment evidence is in [G5-evidence/m6](G5-evidence/m6/). Its original run had 6,604 matching environment comparisons. The planted difference used its own log. G5 reruns the environment and step layers together.

## Deviations and decisions requested

- Recordings run on the engine, but `dixi` still replays the recording through the wrapper. A registered debate has a separate session in the same kernel and rebuilds declarations by replaying its spec. The proposal is to switch recording completion to the held state and derive debate environments from parents at M9. The author and reviewer should decide whether that deferral satisfies G5.
- D-23 omits Fellowship's natural-language goal paragraph and source-position line in human output. Refusal wording lives in Rust and is rendered by `wrap/goal_display.py`. The wrapper receives a printed term; the structured `proof-term-tree` shortcut in PLAN §4.4 is outstanding.
- The backend and type-check route can be selected by CLI option and process environment. The service wraps an existing session. The named per-session settings promised at G4 are outstanding. In particular, changing the process environment while multiple differently configured sessions are active is outside the verified behavior.
- The comparator classifies documented differences. D-19 comparisons continue; other divergent traces stop at their first divergent state. Live shadow comparisons resume after a reset. Its D-16/D-21 classifier uses a multi-name quantifier or a printed fresh-name heuristic. An identical-state count is stronger evidence than a divergence classification. Denials and goal variables are compared as sets.
- M8 depends on review and the author's integration decision for the general audit on main (`076ba68`). This submission leaves M7 DOING.
