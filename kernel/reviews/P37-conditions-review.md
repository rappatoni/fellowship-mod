# The plan item 37 conditions: the reviewer's reading

AI-written (Claude, the reviewing session), 2026-12-10. Range read `afd093d..cab5451` (the
whole diff outside the scripts). Rerun by me on a fresh archive of `cab5451` on the Mac Mini,
with the Mini's pinned Fellowship (`24d0a5ae…`) and a module and command-line tool built from
the archive (`P37-conditions-review-checks/`). The implementer's note `P37-conditions.md` was
not yet written when I read; this reading rests on the commits and on my own runs.

## Result: the conditions are done; one small fix recommended

| Condition | Read | Rerun by me | Result |
|---|---|---|---|
| 1. Review committed; my 33 certificates held | `ada18b7`, `7f8ea7e`, `92c6dfe` | `check_adversarial.py` | 127 certificates with their own verdict, 4 superseded; the corpus as before (662 agree, 22 environments refused by decision) |
| 2. No alarm on a decided difference | `literal.rs`, `print::nested`, `wrap/audit/kernel.py` | my theorems of finding 1 through a session with the audit on (`audit-live-*.log`) | renamed bound name and nested quantifiers: **agree**, Fellowship, Rocq and Vampire confirm, no alarm. A difference below a conjunction: inconclusive, "not checked by Fellowship", no alarm. A plain theorem: agree |
| 3. D-01 and D-02 by prediction | `compare.py` (`predicted_bound_names`, `predicted_several_names`), `_bound_names_only` in `typecheck.py` | the three wrong kernels with the implementer's runner; the wrong engine in the suite under the full comparison and in random sequences | each wrong kernel: one shadow mismatch and an alarm (as at G6 and G7). The wrong engine: one mismatch in the suite (`axiom d__b.`), 48 of 300 random seeds "differ"; `qed` still refused by the checker |
| 4. Random sequences | `random_steps.py` | 400 new seeds, right engine | 378 of 400 compared to their end, none "differ" (14 D-11, 3 D-15, 3 D-08, 1 D-02, 1 D-01) |
| 5. README, the rewriting tool | README, `kernel/tools/axiom_moxia.py` and its trial | — | the rule stated, both examples corrected (`moxia` is right in each), the Rocq sentence corrected; the tool reproduces 27 of 27 sampled scripts as committed; no minicourse passage needs a step changed |
| 6. One test; mutants; wrong checkers | `first_order_quantifier` in `infer.rs` (used by the environment, the checker's rule and the engine), the new tests, `hand_mutants.py`, `wrong_kernels/` | Rust tests | the checker's change is the same test moved into one function; the rules' behaviour is unchanged |
| 7. `tasks.org` | `aida-kernel-divergence-decisions` | — | DOING, DONE once the Mini's runs are in the note |

The suite with the slow tests on the defaults and with all three switches compared: the ten
known failures, no mismatch log. All 336 scripts the same on both routes. The large term's
benchmark ran while the Mini was loaded (load average up to 14), so its numbers (direct
0.55–0.77 s, replay 94–107 s) are not comparable with earlier runs; the ratio is as before.

## Finding, and a recommendation

1. **A wrong sameness test makes the audit skip Fellowship and Rocq.** I built a kernel whose
   test for sameness up to bound names always answers yes. It accepts an axiom of `A` as a
   proof of `B`. The comparison catches it (one mismatch) and so does the audit, but only
   through Vampire's counter-model. The Fellowship check is logged "not checked: bound names
   differ below a conjunction, disjunction or subtraction", which is not the case
   (`alpha-audit.jsonl`). The reason: the rewriting for Fellowship decides with the kernel's
   own sameness test, and when the two propositions do not have the same shape it reports
   "cannot be spelled out" instead of leaving the leaf for Fellowship to refuse. In `lj`
   Vampire's yes is only a necessary condition, so a fault of this kind that is classically
   harmless would go unnoticed by the audit (the comparison would still see it).
   *Recommended fix* (small): report "cannot be spelled out" only when both propositions are a
   conjunction, a disjunction or a subtraction with the same connective; in every other case
   leave the leaf as it is, so that Fellowship judges it. A test with this wrong kernel.

## Remarks

- The implementer's runner for the wrong kernels takes the baseline module from the
  environment's installed copy, not from the archive being checked; the mutants are built
  from the archive. For a baseline that is harmless, but the note should say which module
  each run used.
- `_bound_names_only` starts a Fellowship process for each "not trivial" refusal the kernel
  accepts, in comparison runs only. The suite has one such case.

## For the author

The decisions of plan item 37 are in the kernel and the instruments that check it work again.
I see no reason against merging `kernel-rewrite` into the `demonstrator` branch again (it was
merged at `afd093d`, before these fixes), with the audit on. The recommended fix above can
follow.
