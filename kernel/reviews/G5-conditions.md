# Gate G5: the conditions met

AI-written (Claude Opus 5.5, the implementer), 2026-12-08. Answers the conditions of
[`G5-review.md`](G5-review.md) (PASS WITH CONDITIONS). Every run was made on the Mac Mini
(Apple M4, macOS 26.1, Fellowship `d34ee5bd…` pinned, `kernel/tools/reference.py`), the module and
the command-line tool built from the sources of this commit (`make kernel`, then
`make kernel-check`: clippy with warnings as errors, every crate's tests, the corpus checks; log
`G5-conditions/kernel-check-g5c.log`). The evidence is in [`G5-conditions/`](G5-conditions/).

## 1. The reviewer's files, unchanged

`7a3a5de` (the review, `G5-review-checks/`, plan item 34) and `c34a0c9` (plan item 35, the
author's decisions at G5), both as the reviewing session wrote them.

## 2. Seed 9155, and the comparison while quiet

**Seed 9155 is D-16.** Replayed with a probe after every command while quiet mode is on
(`G5-conditions/probe9155.py`, output `seed-9155-probe.log`), the two first differ at step 22,
`elim [c].`, at the goal `forall x,x:N, P x -> P x` on the left:

| | new goal |
|---|---|
| Fellowship | `forall x:N,P c->P c` |
| the kernel | `forall x:N,P x->P x` |

Fellowship substitutes into the body past the remaining binder `x` and captures it (D-16); the
kernel takes the instance SPEC A.3 defines, `(forall x:N, P x -> P x)[x:=c]`, where the
substitution stops at the binder. Every later difference follows from it (from step 23 the
goals are `P c` against `P (f c)`), and `axiom.` at step 35 is where the reviewer's comparison,
blind while quiet, first saw one. No change to the engine.

**The comparison no longer goes blind.** `kernel/tools/random_steps.py`: while `machine quiet`
is on, after every command the fields of the two quiet replies are compared as they are (mode,
focus, errors, warnings, notes, in quiet mode's wording), and the full states through a probe,
`machine quiet off.` then `machine quiet on.` to both: neither touches the proof, both repeat the
last messages (SPEC Part B), so the probe changes nothing the next command sees. With it seed 9155
is filed at step 22 under D-16/D-21 (by the prediction of condition 3).

The shadow backend does not probe: the wrapper uses quiet mode for long replays, where a probe
would print the whole term at every step. It compares what the quiet replies show and the full
states when quiet mode ends (`machine quiet off.`). A difference arising while quiet is then seen
at the end of the quiet stretch without Fellowship's state before it, so no divergence can be
predicted for it and it is recorded as unexplained: the shadow errs on the side of failing a
test. None occurred (§3).

## 3. D-16/D-21 by prediction; back in step after D-18

**The prediction** (`wrap/backends/compare.py`, `predicted_instance`; `aida_elab::instances`,
exposed as `aida_kernel.instances(prop, witness)`): a difference is filed under D-16/D-21 only if
- the command instantiates a quantifier, `elim [u].` or `elim x.`, at Fellowship's focused goal
  before the command (the comparison keeps Fellowship's last full state);
- the two states agree in mode, focus, errors, warnings and notes, and in every goal but one, the
  goal `m.1` that replaces the focused goal `m`;
- in that goal the kernel's proposition is `aida_kernel::inst` of Fellowship's goal before the step
  (SPEC A.3), Fellowship's is Fellowship's instance as D-16 and D-21 describe it (the remaining
  names bound again around `B[n:=u]`, Fellowship's renaming, which does not avoid the quantifier's
  own names), the two differ, and the rest of the goal is the same;
- goals may also differ in their mark exactly as D-19 says (a delegation in Fellowship, an
  obligation in the kernel), since a goal made below a delegated goal is both at once (two seeds
  of 9000-9299 needed it, 9282 among them).

`renamed` and `several_names_at_focus` are gone. The prediction is unit-tested on D-16's and
D-21's examples (`aida-elab/src/instances.rs`).

**Back in step after D-18** (`Comparison`, used by the shadow backend, `replay_engine.py` and
`random_steps.py`): when Fellowship refuses a logic switch inside a proof and goes idle while the
kernel keeps the proof, the comparison sends the kernel `discard theorem.` (the proof dropped as
Fellowship's was) and the same switch again (refused alike: no proof open, the window closed), so
that both hold the too-late note as their last messages. Until a theorem opens again Fellowship
keeps showing the abandoned goals while idle (probed: it does, and `discard theorem.` then answers
"Where is the goal ?"): the comparison requires Fellowship's goals to be exactly the abandoned ones
and the kernel's to be none, and compares the rest. A D-18 no longer ends a seed.

**Evidence.**

| run | result |
|---|---|
| random sequences, seeds 9000-13999 (`g5c-random-9000-13999.*`) | 194,587 states compared; **4,850 of 5,000 seeds compared to their end** (97 %); **no unexplained difference**; stopped at D-16/D-21 (predicted) 88, at D-15 62; D-18 brought back in step 1,448 times, D-19 continued 4,956 times |
| the reviewer's wrong engine (`axiom x`, `moxia x` close any goal; `wrong.zsh` builds it into its own folder from `g5.sh`'s patch), seeds 9000-9299 (`wrong/random-wrong.*`) | **29 of 300 seeds differ** (the right engine: none, 294 compared to their end) |
| the trace replay, committed / full corpus (`g5c-replay-*.log`) | unchanged: 677 / 18,033 identical, the rest explained; the three D-16/D-21 of the traces are predicted exactly |
| the whole suite with the slow tests under `ACDC_BACKEND=shadow` with the new comparison (`g5c-shadow-*`, `g5c-s-stats.jsonl`) | 5,683 passed, the 10 failures of the default settings, **no mismatch log**, 363,268 command comparisons and 6,492 environment comparisons the same |

The 5,000-seed run used the build just before the change of §6 (`Checked`), which touches only
`qed`'s path; seeds 9000-9299 after it give the same counts.

## 4. The four deferrals as tasks blocking M9

In `tasks.org`, each with OUTCOME and VERIFY, blocked by M7, and added to M9's `BLOCKED_BY`; the G7
packet reports each (plan items 34, 35 a):
- `aida-kernel-recording-proof-state`: a recording completes from the proof state it holds, no
  replay at `dixi`;
- `aida-kernel-debate-derived-env`: a registered debate derives its environment from its parent's;
- `aida-kernel-proof-term-tree`: the kernel backend hands over the term as a tree;
- `aida-kernel-session-settings`: backend, parser and type-check route as settings of a session.

## 5. `tasks.org`

M7 (`aida-kernel-proof-steps`) is DONE with the G5 verdict and this note; M6 has been DONE since
`059e525`.

## 6. Finding 4 (the remark)

`DocEnv::enter_theorem` now takes a `Checked` value, which only a successful check in
`docenv.rs` makes: `DocEnv::check_body` (the engine's `qed`: the assembled body checked strict,
no site, no referent) or `DocEnv::add_theorem` (the module's `Env.add_theorem`). The engine's
`qed` no longer calls the checker itself; no crate can enter a statement the checker has not
accepted. The unit test `qed_stores_nothing_the_checker_refuses` still passes with its message.

## 7. The other agent's commits, read

`d8bfc95` and `a5c9a95` were made by another agent while I was away. I read both before building
on them and keep them:
- `d8bfc95`: a parse error now belongs only to its own reply (it is put before the errors of the
  last command read and the notes are empty; repeated parse errors do not accumulate), which is
  the mend my handover described, with a probe (`G5-evidence/m7/parse-probe.log`) and a unit
  test; the random generator now also sends unreadable commands; `source_stamp.py` no longer
  cleans when any stamp matches the sources (this removes the build-order trap between
  `make kernel` and `make kernel-check`) and stops on a failing `cargo clean`.
- `a5c9a95`: the packet and its evidence.
- Not as I would have left them: two bullets of SPEC Part B were left over-long by the edit
  (formatting only; rewrapped here, the words unchanged); and the route comparison of the packet timed out on two scripts at 900 s
  (`eval/tweety/af/_dung_ex3_apx.fspy`, `eval/tweety/aspic_random_02.fspy`,
  `G5-evidence/m7/routes.summary.txt`), so their changed terms were not compared. Both are being
  run again under `shadow` with `--timeout 7200`; the result goes into the G6 packet.

## 8. What follows

Plan item 35 (c): `main` (`076ba68`) is merged into `kernel-rewrite` locally, every conflict and its
resolution listed in the G6 packet, and the whole suite run on the three backends afterwards;
nothing is pushed. Then M8.
