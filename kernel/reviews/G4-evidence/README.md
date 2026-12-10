# Evidence for the G4 packet

Written by the implementing model (Claude Opus 5.5).

- `mini-provers/` — plan item 27: Rocq 9.3.0 and Vampire 5.1.2 on the Mac Mini, the versions
  and paths on both machines, and `kernel/tools/prover_check.py` on nine kept certificates of
  the G3 triple check: 32 results, identical on both machines.
- `triple-mini/` — G3 condition 3: `kernel/tools/triple_check.py` (with the condition's two
  fixes) on the full corpus on the Mac Mini (kernel `bc76dc3e…`, fsp `d34ee5bd…`, Rocq 9.3.0,
  Vampire 5.1.2, `--jobs 8`, 25 min 33 s): `REPORT.org`, `results.jsonl.gz`, `run.log`. Every
  one of the 18,055 certificates has the same closing, Rocq and Vampire outcome and the same
  first Rocq or Fellowship error as the MacBook's run (`../G3-evidence/triple/`).
- `export-trial-mini/` — the export trial of plan item 12 on G0's 200 certificates on the Mac
  Mini: 179 compile as exported; every certificate as on the MacBook
  (`../G3-evidence/export-trial-m4/`).
- `generator-mutants/run.log` — G3 condition 2: `kernel/tools/generator_vs_mutants.py` on
  a `git archive` of `ad55e3f` on the Mac Mini, seeds 500,000–502,999 (the reviewer's), all 19
  wrong checkers of `../G3-review-checks/hand_mutants.py`: the unchanged checker 0
  disagreements; `lj-keeps-conclusions-in-t*e` 14, `mutilde-term-keeps-conclusions-lj` 10,
  `instance-drops-the-other-names` 435, `subst-variant-ignores-the-body` 26 (all 0 at G3),
  with the mutation kinds of the disagreeing seeds.
- `shadow-parser/` — M5, the parser switch: the whole suite with the slow tests
  (`pytest -q -n auto -m "slow or not slow" tests`, `ACDC_PARSER=shadow`, `ACDC_FSP` the Mac
  Mini's pinned build, the binding built by `make kernel` on the Mac Mini): 5,450 passed, the
  10 failures of G0, 143 skipped, 4 xfailed; 502,690 texts compared (502,657 read by both with
  the same tree, 33 refused by both), no mismatch (`stats.jsonl`, one line per worker).
- `shadow-both/` — M5, both switches: the whole suite with the slow tests under
  `ACDC_PARSER=shadow ACDC_TYPECHECK_ROUTE=shadow` on the Mac Mini (`run.log`): 5,444 passed, the
  10 failures of G0, 149 skipped (the same tests and reasons as the baseline run with both
  switches at their defaults, `baseline.log`; Graphviz is not on the path of a non-login shell
  there, hence 6 more skips than in `shadow-parser/`), no mismatch. Compared (`stats.jsonl`):
  548,069 texts (548,036 read by both alike, 33 refused by both) and 7,838 type checks (7,834
  accepted by both; 4 refused by both, Fellowship's reason `Not_trivial` and the kernel's
  `Not_trivial`). 2 min 15 s against 1 min 28 s for the baseline.
- `adversarial-terms.md` — G3 review section 7: every certificate of
  `kernel/tests/adversarial/terms/` (95) with its expected verdict, the report of
  `aida-kernel check` and that of `aida_kernel.check_certificate`: all 95 the same.
- `bench/kernel-2026-12/m5/` (beside the benchmark scripts, not here): the benchmark rows
  (`m5-bench.jsonl`), the IRIS profile (`m5-profile.json`), the suite timings
  (`suite-times.jsonl`) and the sweep of the type check's two routes (`typecheck-sweep.jsonl`);
  `bench/kernel-2026-12/REPORT.org`, section M5, describes them.
