# Review of gate G7 (M9: the cut-over to the kernel)

AI-written (Claude Fable 5.2, the reviewing session), 2026-12-09. Packet: `G7-packet.md` at
`ddfb299`; range `2923d7b..ddfb299`. My scripts and logs are in `G7-review-checks/`;
everything was run on the Mac Mini on a fresh archive of `ddfb299` with the Mini's pinned
Fellowship (`24d0a5ae…`) and a module and command-line tool built from that archive.

## Verdict: PASS WITH CONDITIONS

The kernel can become the default. On the final commit nothing wrong enters a document
without the checker, the two routes agree on the whole suite and on all 335 scripts, the
installation works without Fellowship, and the speed targets are met. The conditions concern
what the background audit may cost on the author's machine, one comparison the packet left
out (I ran it; it is clean), and two messages. The merge is the author's decision; my advice
is in the last section.

## What I did, and what I did not

| Duty | Done by me | Result |
|---|---|---|
| The suite on the new defaults, on the Fellowship route, both compared | whole suite with the slow tests, three times (`last-*.txt`) | 6,177 passed and 15 failed on each: the ten of §10 of the packet, and five of `test_review_course.py` that need `.venv/bin/acdc`, which my archive did not have yet (my set-up, not the code; they pass in the later runs) |
| **All three switches compared** (PLAN §13) | `ACDC_BACKEND=shadow ACDC_PARSER=shadow ACDC_TYPECHECK_ROUTE=shadow`, and the kernel backend with the parser and the type check compared (`shadow-counts.log`) | the ten, no mismatch log: 577,830 commands and 8,696 environments the same, 900,275 texts read alike and 32 refused by both, 15,021 type checks accepted by both and 4 refused by both. The packet's shadow run set the backend only (finding 2) |
| All scripts on both routes | `script_sweep.py` | 335 of 335 the same |
| The wrong engine of G5 | a proof by steps, a recording completed at `dixi`, 300 random sequences of new seeds | `qed` refused by the checker; `dixi` refused by the checker, the argument not registered (34 a keeps the check); 24 of 300 sequences differ. Right engine, 400 new seeds: no unexplained difference, 388 compared to their end |
| The three wrong kernels of G6; a wrong engine and checker through a session | as at G6 | each caught by the comparison and by an alarm; the session's wrong theorem raises an alarm; with the right module all three tools confirm |
| What the new entry points let in | read `Env.derive`, `Session.recording`, `snapshot`, `finish_recording` and the module's list of functions | `derive` copies declarations the parent already holds, in the parent's order; a recording is completed by the session's own `qed`; nothing enters unchecked. A name of a recording's statement cannot be declared again before `dixi` (the wrapper refuses; `probe-redeclare.log`) |
| Installation without `fsp`, `pexpect`, `lark` | the packet's script on my archive, and four more scripts in that venv | the venv holds `acdc`, `aida-kernel`, `pip`; scripts, a debate and a service check run; `--backend fellowship` is refused naming what to build |
| Defaults | a session with no switch set (`probe-defaults.log`) | backend `kernel`, parser `kernel`, type check `direct`; no child process |
| Benchmark | `m5_bench.py`, three runs, alone on the machine | the 44,969-node term: 0.43 s on the direct route against 74 to 76 s replayed; 0.029 s by the command-line tool; as the packet says |
| The checker since its mutation run | `git log` on `kernel/crates/aida-kernel` | unchanged since the G4 conditions (1,234 lines); the mutation result stands |
| The cut-over diff | `98a3f7c`: switches, command line, packaging, `Makefile`, fixtures, the changed tests | as described; no test weakened (one expects the route's own artifact, one is pinned to Lark, whose messages it tests) |

Taken from the packet, not rerun: the three tools on all 18,051 accepted certificates (Rocq
confirms 18,044, seven outside the export by rule; Vampire contradicts none); the 301,268
trees equal to the reading of the printed term; the tests of the four deferred pieces (they
ran in my suites); the step and declaration benchmarks; the two scripts Fellowship cannot
finish; the list of minicourse passages. Not read line by line: `tree.rs`, the documentation.

## Findings

1. **Auditing one large term costs minutes and gigabytes.** The audit is on by default and
   checks one accepted result in 50 in the background. For the benchmark term (44,969 nodes)
   the check ran 408 s, its largest process took 3.3 GB, and it ended "inconclusive:
   timeout" (`audit-big.log`). On `aspic_random_02.fspy` macOS ended Fellowship at 31.6 GB.
   The worker runs at low priority but nothing bounds its memory. On an 8 GB machine a
   sampled large term can push the session's work into swap.
2. **The packet's comparison of the routes left two of three switches out.** Since the
   cut-over `ACDC_BACKEND=shadow` reads with Lark and replays the type check, so the kernel's
   reader and the direct type check were not compared in that run. I ran the suite with all
   three compared: no mismatch. `make` has no target for it.
3. **Without the kernel's module `acdc` ends with Python's bare message** ("No module named
   'aida_kernel'"; `no-kernel-module.log` shows my simulation of it). `make kernel` skips the
   build without Rust, and the default then cannot start. It should say what to build, or to
   use `--backend fellowship`.
4. **With the extra installed, Lark, pexpect and the Fellowship backend are still loaded** on
   the kernel route (`probe-defaults.log`); none is used and no process is started. A cost at
   start-up only, and not what the packet says ("imported only on the Fellowship route").
5. **`wrap/kernel_env.py`'s header still says** that `fellowship` is the default and that the
   steps are Fellowship's on every setting.
6. **The Fellowship route's slower suite** (79 s at M7, 138 s now), which the packet leaves
   unexplained: in my runs the whole suite on that route took 90 s at G5 (before `main` was
   merged) and 150 s now, and the compared run took 95 s at G5, 162 s at G6 (after the merge)
   and 158 s now. The step came with the merge of `main`, not with M9.

## For the author

1. **The audit's cost** (finding 1). I recommend a bound on memory per tool and one on the
   size of a term the Fellowship check takes on, both logged as "not checked: too large", with
   defaults fit for your MacBook (I suggest 1 GB and 60 s). Until then, `ACDC_AUDIT=off` on
   the MacBook when you work on the large evaluation scripts.
2. **The nine open differences** (packet §9: D-01 to D-06, D-08, D-11, D-17). The kernel
   copies Fellowship in each. None has to be decided before the merge; each can become a task.
3. **The ten failing tests** have one cause (a pinned text with the negation wrapper against
   the term produced today). They fail on `main` as well. Pins or unfolding: yours to decide.
4. **Parse errors now come from the kernel's reader**: their wording differs from Lark's.
5. **Before a merge**: `main`'s working tree has an uncommitted change to `tasks.org` (the
   task I added for the tests that depend on the number of workers); commit or stash it, or
   the merge stops there. After the merge `make install` builds the kernel's module (Rust,
   as for adf-bdd) and Fellowship; the audit wants Rocq and Vampire for its other two checks.

## Conditions

Reported in a short note `kernel/reviews/G7-conditions.md`. Condition 2 before the merge; the
others may follow it if the author prefers.

1. Commit unchanged: this review, `G7-review-checks/`.
2. **The audit bounds its cost**: a memory bound for each tool it starts (the whole process
   group) and a bound on the size of a certificate the Fellowship check takes on, each
   settable, logged as inconclusive with its reason, never an alarm; a test for each; the
   benchmark term's audit measured again. Defaults as the author decides (For the author, 1).
3. **A make target for the full comparison** (all three switches on `shadow`), named in the
   README beside `make test-fellowship`, and run for the note.
4. **A missing kernel module** gives a message naming `make kernel` and `--backend
   fellowship`; a test.
5. The header of `wrap/kernel_env.py` says what is the case; the packet's sentence on imports
   is corrected in the note (finding 4), or the imports are made lazy.
6. `tasks.org`: M9 `DONE` when 1 to 5 are done; the proposals of packet §11 and the open
   questions of §10 stay the author's.

## On the merge

With condition 2 done I see no reason against merging `kernel-rewrite` into `main`: the old
route stays whole behind `--backend fellowship` and is tested by `make test-fellowship`, so
the step can be undone per session by one option. What the review cannot show: the two
routes are compared on the suite, the scripts and the corpus, not on every document; the
audit and the listed differences are what covers the rest.
