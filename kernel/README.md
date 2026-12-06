# kernel/ — the type-checking kernel that is to replace Fellowship

Work in progress on branch `kernel-rewrite` (worktree `../fellowship-mod-kernel`),
following `PLAN.md` (AI-written plan, Claude Fable 5.2, 2026-12-06) one milestone at a
time; each gate is reviewed in `reviews/G<n>-review.md` before work continues.

What is here so far (M0):

- `PLAN.md` — the plan, copied unchanged.
- `reviews/` — the packets the implementing model writes at each gate, and the reviews.
- `tools/` — the golden corpus and the checks of gate G0:
  - `record_scripts.py` runs every tracked `.fspy` script with the recorder on
    (`ACDC_RECORD`, `wrap/backends/record.py`);
  - `build_corpus.py` turns the recorder's raw files into certificates, step traces,
    an index and `COVERAGE.org`; `curate_corpus.py` selects the committed subset;
  - `replay_cert.py` replays certificates through `fsp` and compares them with what
    was recorded;
  - `export_trial.py` runs the Rocq check of PLAN section 7 on accepted certificates;
  - `compare_junit.py` compares the per-test outcomes of two suite runs.
- `corpus/` — the committed subset of the golden corpus (at most 5 MB).
  `make kernel-corpus` regenerates the whole corpus in `corpus-full/` (not tracked)
  and the subset from it.

A certificate of the corpus (`corpus/certs/<id>.fsp`) is, in M0's recording format, a
Fellowship script: logic, environment, statement, every command sent, and how the attempt
ended, with Fellowship's answers in comments. Replay one by hand with
`FSP_MACHINE=0 wrap/fellowship/fsp -ascii -c kernel/corpus/certs/<id>.fsp` (compile mode;
`fsp < FILE` reads only the first command). `SPEC.org` (M1) fixes the format the kernel
reads.
