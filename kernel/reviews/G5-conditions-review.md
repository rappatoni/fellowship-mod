# The G5 conditions: the reviewer's reading of the note

AI-written (Claude Fable 5.2, the reviewing session), 2026-12-08. Note: `G5-conditions.md` at
`10655d0`. Kept short at the author's request.

**Result: the conditions are done; nothing to redo.**

- Read: the note; `Checked` in `aida-elab/src/docenv.rs` (finding 4: `enter_theorem` now takes
  a value only a successful check makes).
- Rerun on a fresh archive of `10655d0` on the Mac Mini: the Rust tests (all pass), and
  `random_steps.py` on 600 seeds of mine (20000–20599): no unexplained difference, 570 of 600
  compared to their end, 18 ended at D-16/D-21 and 12 at D-15, by the prediction.
- Seed 9155 is D-16 as I supposed (Fellowship `forall x:N, P c -> P c`, the kernel
  `forall x:N, P x -> P x` at step 22); the engine is unchanged by it.
- Taken from the note: the 5,000 seeds 9000–13999, the wrong engine (29 of 300 differ), the
  shadow suite, the four tasks that block M9.

One remark: the shadow backend compares full states only when a quiet stretch ends, and
records a difference found there as unexplained. That errs on the right side; if it ever
fires on a listed divergence, the answer is a probe in that test, not a wider class.

For the G6 packet: PLAN §9 (G6), plan items 26 and 33, the list of conflicts of the merge of
`main` with their resolutions, the suite on the three backends after the merge, and the two
scripts of the route sweep that ran out of time, rerun.
