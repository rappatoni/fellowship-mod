# Gate G6 packet — M8 kernel audit

AI-written by Codex (GPT-6).

Submitted for independent review on 2026-12-08. The implementation is `113b073..f7e8f6a` on `kernel-rewrite`. M8 remains DOING until the reviewer records a disposition. The cut-over and the four M9 prerequisites stay at G5’s disposition.

## Implementation and review surface

- `dc39961` registers `kernel` and `kernel_refused` with the shared audit. The wrapper’s direct type check, the Python `Env.check` and `Env.add_theorem` bindings, and a completed body checked by the engine’s `qed` can submit certificates. An unfinished proof or malformed `qed` command has no completed proof to sample. Accepted and refused certificates use separate deterministic hash rates, 1/50 and 1/200. The session queues selected results and returns. Worker checks run with public issues disabled throughout the gate runs.
- `wrap/audit/fellowship_leg.py` starts a fresh pinned Fellowship. The Rust reader prints the certificate term in wrapper syntax. Lark, wrapper resolution, instruction generation, Fellowship execution and reconstructed-shape comparison perform the reference check. An acceptance also compares open sites. A reference acceptance of a refused term, a reference refusal of an accepted term, a supported Rocq export that fails to compile, or a Vampire countermodel raises an alarm. The worker distinguishes a reference refusal from a child-process failure. On the full corpus, the default acceptance sampler selected 347 original terms. All 347 passed original replay. The recorded sample includes the ID and result of each attempt. [Original replay sample](G6-evidence/reference/original-sample.jsonl)
- The accepted leg closes the certificate in scratch, verifies strict acceptance, replays the closed proof in Fellowship, and invokes Rocq and Vampire. An unsuccessful closing is inconclusive. The log identifies closings that use full logic for a minimal certificate. Vampire checks classical TFF with nonempty sorts. It retries contradictory premises using the axioms named in the closed term. Contradictory restricted premises or an unresolved consistency check give no positive confirmation. See `wrap/audit/kernel.py` and plan item 26.
- `32bfffd` narrows the pre-export decision to a declared affine symbol (D-06), a non-sort symbol used as a sort (D-05), or an axiom/denial name colliding with a declared symbol or a first-order binder (D-17). Production and the corpus driver use the same function. The initial gate run exposed over-exclusion of ordinary axiom arguments and continuation binders. Recomputing both rules across all eligible certificates changed 1,580 records. Each went through all three tools again. All 1,576 newly eligible exports compiled. Four retained the more precise first-order-binder label. The full report incorporates these reruns by certificate ID.
- `wrap/fellowship/interpreter.ml` emits `Arguments ex_intro _ _ & _ _.` in LJ and LK exports. `interpreter_proof_terms.ml` makes the type of false elimination explicit, applies the negative continuation introduced by subtraction, and handles capture of an outer continuation in the negative half of classical subtraction. Only the Rocq translation uses that last adjustment. Both native builds passed replay before the pin file changed. No calculus rule or recorded adversarial expectation changed.

## Native references and corpus checks

| Check | MacBook | Mac Mini |
|---|---:|---:|
| Reference SHA-256 prefix | `dcd3b491` | `24d0a5ae` |
| Recorded session replay | 703/703 | 18,067/18,067 |
| Compile-mode replay | — | 13,488 OK, 4,579 session-only, 0 failures |
| Script expectations | 2,084/2,084 | 2,084/2,084 |

Each binary was built natively from the same OCaml sources. Compile mode stops at the first refusal, while session replay covers the later commands in those 4,579 recordings. The recorded commands are `make -C wrap/fellowship`, `kernel/tools/replay_cert.py --fsp NATIVE CORPUS` (also `--compile` on the Mini), `kernel/tools/run_corpus_src.py --fsp NATIVE RECORD kernel/corpus-src kernel/tests/adversarial/steps`, then `kernel/tools/reference.py`. The `NOT pinned` labels in candidate logs record the order of verification. [MacBook](G6-evidence/reference/macbook.log) · [Mac Mini](G6-evidence/reference/mini.log)

The exporter regression run directly compiled the generated Rocq file for all 124 prior subtraction failures and all 58 prior hint-only cases. All 182 compiled as written. The unchanged historical trial driver, `kernel/tools/export_trial.py` with the original 200 IDs (`--ids kernel/reviews/G0-export-trial/results.jsonl`), reached 185/200 compilations (G4 had 179/200). Fourteen files reached Rocq and were refused, and one attempt stopped at Fellowship replay. This driver uses the G0 prototype closing, which handles denials differently. With the production closing, all 200 of those same IDs compiled, including the 15 unresolved by the prototype. [Fixed regression cases](G6-evidence/export/regression.jsonl) · [Historical trial](G6-evidence/export/REPORT.org)

The full run used an immutable copy of `kernel/target/release/aida-kernel` and `kernel/tools/triple_check.py CLI kernel/corpus-full OUT --jobs 8`. Every one of the 18,051 eligible IDs occurs exactly once in the assembled results. The closing passed strictly for all 18,051. Of these, 4,810 minimal certificates were closed in full logic. The Rocq results below include the eligibility reruns.

| Tool | Outcome | Certificates |
|---|---|---:|
| Rocq | confirmed | 18,044 |
| Rocq | not checked by Rocq: an axiom's name also a symbol or a first-order binder (D-17) | 4 |
| Rocq | not checked by Rocq: a declared constant used as a sort (D-05) | 2 |
| Rocq | not checked by Rocq: the affine name _ declared as a symbol (D-06) | 1 |
| Vampire | confirmed | 14,878 |
| Vampire | no information: restricted axioms Unsatisfiable | 3,144 |
| Vampire | not first-order | 27 |
| Vampire | no information: restricted axioms no status | 1 |
| Vampire | inconclusive (no status) | 1 |

Vampire retried 6,219 with restricted axioms. The results include inconclusive tool statuses. The first corpus run was superseded when rebuilding the CLI replaced the executable during verification. The reported run used a private copy with SHA-256 `b6e0e3cac7b8669b102c0e67f2b11d6e0d46c1e7766887081129a1c73627246f`.

One Fellowship replay exceeded the initial 120-second limit. It was run again with `--fellowship-time 900` and completed with a Rocq confirmation. `f7e8f6a` distinguishes an interrupted invocation from a logical refusal. The previously divergent closing of `8fbc73219d3c3823` now uses the corrected site proposition recorded at G4 conditions §4, and compiled. The D-21 statement about intermediate goals still applies. [Full report](G6-evidence/triple/REPORT.org) · [Per-certificate results](G6-evidence/triple/results.jsonl.gz) · [Coverage and reruns](G6-evidence/triple/coverage.log) · [D-21 closing comparison](G6-evidence/triple/d21-closing.diff)

## Wrong kernels and worker behavior

`sh kernel/reviews/G6-evidence/mutants/run.sh FRESH_OUTPUT` builds three isolated wheels offline, then runs the production shadow type check and the background audit against each witness. Each unmodified control refused the witness and had zero shadow mismatches. Each defective build accepted it strictly, produced one shadow mismatch, and caused the detached worker to write an alarm. No witness or expected verdict in the adversarial corpus was edited.

| Changed check | Witness | Original and closed Fellowship replay | Vampire |
|---|---|---|---|
| First-order freshness guard removed | Generalization with a variable already in a hypothesis | Both refused | Countermodel |
| LJ conclusion drop disabled | Peirce’s law | Both refused | Classically confirmed |
| Leaf proposition identity always succeeds | A proof of one atom offered for another | Both refused | Countermodel |

All three failures prevented a Fellowship export, so Rocq did not run on these particular witnesses. Peirce’s law cannot yield a classical Vampire countermodel. In each of the other two cases, the alarm recorded independent disagreements from Fellowship and Vampire. Actual alarm bodies include the kind, per-leg verdicts, logic, tool versions or binary hashes, and the certificate digest. The certificates and proof transcripts stay local. The issue-hook tests use a stub. [Controls, shadow records and public bodies](G6-evidence/mutants/)

The policy for a stalled worker was exercised with a real detached process running a 20-second check. The submitting process queued five further jobs inside the test’s 10-second bound. An additional real worker ran a valid proof with Rocq and Vampire absent from `PATH`. It logged both missing tools and the overall `inconclusive` verdict, confirmed both Fellowship legs and raised zero alarms. [Stall test](G6-evidence/suites/stall.log) · [Missing-tool record](G6-evidence/suites/missing-tools.jsonl)

## Merge, builds and suites

`8a4b09d` merged main at `076ba68` after G5. The sole textual conflict was `Makefile`. The `.PHONY` hunk retained main’s `bass` and the branch’s kernel, corpus and Fellowship targets. The `install` hunk retained the branch’s `venv adf-bdd fsp` prerequisites and kernel build, alongside main’s soft BAss step. `README.md`, `tasks.org`, `tests/conftest.py`, `tests/test_service.py` and `wrap/cli.py` merged cleanly and were checked for interactions. `113b073` records the post-merge run. Each backend had 6,129 passes and the same ten baseline failures. Shadow recorded 577,127 matching command comparisons and 8,662 matching environment comparisons. [Post-merge evidence](G6-evidence/merge/)

On the Mini `make kernel` built the module, and `make kernel-check` passed workspace Clippy with warnings denied, Rust tests, release build, adversarial certificates, committed corpus and the property checks. The module and CLI source stamps agreed. The two audit test files passed 43/43. The whole-suite command was `.venv/bin/pytest -q -n auto -p no:cacheprovider -m 'slow or not slow' tests` once per `ACDC_BACKEND`, using the checkout’s native `ACDC_FSP`, separate shadow logs and the suite’s audit-off fixture. [Build and suite evidence](G6-evidence/suites/)

| Backend | Passed | Failed | Skipped | Expected failures | Duration |
|---|---:|---:|---:|---:|---:|
| Fellowship | 6,156 | 10 | 163 | 4 | 223.46 s |
| Kernel | 6,156 | 10 | 163 | 4 | 176.07 s |
| Shadow | 6,156 | 10 | 163 | 4 | 231.60 s |

All three failure-ID lists exactly match the ten recorded after the merge. Shadow counted 580,341 matching command comparisons and 8,731 matching environment comparisons. None of the three runs wrote a mismatch file. The times are verification-run durations under concurrent load. A checksum comparison of 2,176 tracked source, test, script, certificate and configuration files found zero content differences between the worktree and Mini. [Source equivalence](G6-evidence/suites/source-equivalence.txt) · [Shadow counts](G6-evidence/suites/stats-shadow.jsonl)

## G5 follow-up and review status

The two G5 scripts were resubmitted under shadow using `kernel/tools/route_mutants.py --lk-in-lj --jobs 2 --timeout 7200`. `eval/tweety/aspic_random_02.fspy` emitted 164 unchanged and 948 changed terms. Of the changed terms, 160 were accepted by both routes, 721 were refused by both, and 67 were accepted only by replay (44 direct `AnnotationMismatch`, 17 `Not_trivial`, 6 `Undefined`). No changed term was accepted only by the kernel. Of the unchanged terms, 48 were accepted by both. The other 116 have agreeing site checks and no usable reference verdict: one Fellowship EOF followed by 115 attempts on the lost session. The historical harness labels those rows `refused Unknown`. No shadow mismatch file was created.

`eval/tweety/af/_dung_ex3_apx.fspy` reached 7,200 seconds and emitted no term comparison. Its G5 CLI comparison had completed. The extended rerun therefore supplies no changed-term evidence for this file. The raw rows preserve both the timeout and the lost-session messages. [Route summary](G6-evidence/routes/summary.txt) · [Raw route results](G6-evidence/routes/results.jsonl.gz)

The packet requests G6 review under plan items 26, 32(d), 33 and 35. The reviewer owns the gate verdict. There are no changes to `DIVERGENCES.org` or supervision project state.
