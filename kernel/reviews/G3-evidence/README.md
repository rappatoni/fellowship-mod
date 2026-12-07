# Evidence for the G2 conditions (Mac Mini, 2026-12-07)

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
