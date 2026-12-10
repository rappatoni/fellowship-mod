# M2 evidence (Mac Mini, 2026-12-06)

Logs of the runs behind the M2 entry of `tasks.org`, kept for the G2 packet; written by the
implementing model (Claude Opus 5.5). Fellowship: the Mac Mini build pinned in
`kernel/reference-fsp.sha256` (`0e4c7aa2…`), except where a log names another. The kernel:
`kernel/target/release/aida-kernel` built from commit `c8b39a0` (SHA-256 `b7ec09ae…`).

- `corpus-build.log` — `make -o install kernel-corpus` (its summary lines): the corpus scripts and
  `kernel/tests/adversarial/steps` with every expectation met, ILTP, 18,067 distinct attempts.
  The first `trace_to_cert.py` run failed on four certificates (a site looked up by
  Fellowship's mark below a delegated goal, D-19); `m2-run.log`'s lines are the run after
  the fix: 18,067 certificates, 0 failed; the subset 708 attempts, 4,997,940 bytes.
- `replay-session.log`, `replay-compile.log`, `replay-subset.log` — `replay_cert.py` on the
  full corpus (session and compile mode) and on the committed subset.
- `suite.log` — `pytest -n auto tests`: the ten failures known on `main` (plan item 18).
- `m2-cargo.log` — `cargo build --release`, `cargo test` on the Mini.
- `m2-parse-diff.log` — `kernel/tools/parse_diff.py` on `kernel/corpus-full` (18,068 trace
  files) and 20,000 generated texts each for propositions and proof terms.
- `m2-subst.log`, `m2-sorts.log`, `m2-probe.log` — `kernel/tools/m2_checks.py` (20,000
  generated substitutions, every recorded `elim [t]`, every recorded declaration, statement
  and cut, 20,000 live probes).
- `m2-fuzz.log` — `cargo +nightly fuzz run read_print` for 600 seconds (the summary; the
  first run found the ill-sorted application head of SPEC C.3, fixed before this one).
