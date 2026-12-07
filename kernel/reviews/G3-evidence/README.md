# Evidence for the G3 packet

## The G2 conditions (Mac Mini, 2026-12-07)

Logs behind the conditions of `kernel/reviews/G2-review.md`, for the G3 packet; written by the
implementing model (Claude Opus 5.5). Fellowship: the Mac Mini build pinned in
`kernel/reference-fsp.sha256` (`0e4c7aa2…`). The kernel: `kernel/target/release/aida-kernel`,
SHA-256 `44fb23fd…` (the tree of the condition commits), except the regeneration's corpus
check, which ran before the Rust changes (`c44443bb…`, the G2 rules) and was repeated with
`44fb23fd…` (`check-full.log`).

- `mutants/` — condition 1: `cargo mutants -p aida-kernel -j 4 --timeout 60` (cargo-mutants
  27.1.0) in a clean copy of `kernel/` (sources, committed corpus, adversarial tests). 174
  mutants: 133 caught, 0 missed, 3 timeouts, 38 not compiled. Per file (caught / missed /
  timeout / not compiled): `alpha.rs` 45/0/0/0, `check.rs` 45/0/0/13, `env.rs` 7/0/0/0,
  `infer.rs` 14/0/2/4, `store.rs` 13/0/0/16, `subst.rs` 9/0/1/5. Every "always succeeds"
  mutant (`Ok(())`) of `fresh`, `fresh1`, `cut_binder`, `annotation`, `witness`, `formula`,
  `leaf`, `term`, `ctx` compiles now and is caught. The 38 not compiled all return
  `Default::default()` of a type that has no default value (the store's ids, the nodes of
  propositions, sorts and terms, `Site`, a generic `T`). The three timeouts make a loop
  endless (`Sigma::reset` with `>=` or `==` at an empty undo stack; `fresh_variant` with its
  test inverted) and are detected by the timeout.
- `growth-text.log` — condition 3: `make kernel-growth` (`kernel/tools/check_text_growth.py`),
  four shapes from 5,000 to 40,000, time per node inside the process, all within ±25 %.
- `regen-and-bench.log` — the certificates of the full corpus written again by the current
  `trace_to_cert.py` and the subset selected again (703 attempts, 4,998,420 bytes, 386 of 393
  feature combinations, all replayed), the corpus checks, and the benchmark term of PLAN §8
  (`bench/kernel-2026-12/doubled-chain-k9.cert.gz`, written by `kernel/tools/bench_term.py`:
  the doubled chain, k = 9, Fellowship's term of 580,931 characters with 2,045 open sites and
  the 44,969-node sent term): accepted, every site as Fellowship gives it, 26.4 ms median in
  the process; it needs 162 levels of nesting (`cargo run --release --example nesting_depth`).

## M4 (2026-12-07)

Written by the implementing model (Claude Opus 5.5). Fellowship from here on: the builds
with the exporter fixes (`kernel/reference-fsp.sha256`; MacBook `4779fd96…`, Mac Mini
`d34ee5bd…`). The kernel: commit `89b3daa` (MacBook build `674e34ee…`, Mac Mini build
`bc76dc3e…`; `aida-kernel` unchanged since `3977ecb`).

- `fsp-m4/` — plan item 12: the exporter fixes rebuilt on both machines and replayed before
  pinning (MacBook: committed subset and step scripts; Mac Mini: full corpus in session and
  compile mode, step scripts).
- `mutants-m4/` — the mutation run of condition 1 again after M4, same command, on a clean
  archive of `89b3daa` on the Mac Mini: 174 mutants, 133 caught, 0 missed, 3 timeouts, 38 not
  compiled; per file and mutant by mutant identical to `mutants/`.
- `check-full-m4.log.gz` — `check_corpus.py` on the full corpus (18,067) with `bc76dc3e…`:
  18,048 agreements, 11 listed divergences, 8 outside the fragment (as at G2).
- `adversarial-terms.md` — every certificate of `kernel/tests/adversarial/terms/` (55): the
  expected verdict, the kernel's, and for the 28 accepted ones the kernel's verdict on their
  closing. All agree; every closing is accepted strict.
- `first-order-by-source.md` — the 2,590 first-order certificates of the full corpus by the
  source that first recorded them: the kernel's verdict (2,584 agreements, 6 listed
  divergences, none refused, none outside) and the triple check's outcomes (columns over
  the 2,582 the triple check selects).
- `generator/run.log` — `kernel/tools/gen_fuzz.py` (condition 5) as committed with this
  README, seeds 0–39,999 on the Mac Mini, `--jobs 9`: counts per family, mutation kind and
  verdict (for a left-out binder, the kernel's code beside Fellowship's answer); no
  disagreement, no generator fault.
- `pytest-m4.log` — the suite (`pytest -q -n auto tests`, `ACDC_FSP` the Mac Mini's pinned
  build `d34ee5bd…`, the tracked tree of `89b3daa`): 5,210 passed, the 10 failures of G0,
  68 skipped, 4 xfailed.
- `triple/` — `kernel/tools/triple_check.py` on the full corpus on the MacBook (Rocq 9.3.0,
  Vampire 5.1.2, `--jobs 3`, Vampire 10 s): `REPORT.org` (the tables), `results.jsonl.gz`
  (one line per certificate), `run.log`, and `unconfirmed/<id>/` with the closed
  certificate, the Fellowship script, the exported `.v` and the TPTP problems of the 219
  certificates that are not confirmed by Rocq or whose closing failed or that are not
  first-order. The split of contradicting axioms by source was added afterwards with
  `--reclassify` on the same run's files.
- `export-trial-m4/` — plan item 12's rerun of the export trial: G0's driver
  (`kernel/tools/export_trial.py`, with its prototype closing, which has no denials) on
  exactly G0's 200 certificates (`--ids kernel/reviews/G0-export-trial/results.jsonl`).
