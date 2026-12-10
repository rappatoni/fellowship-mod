# The G4 conditions: the reviewer's reading of the note

AI-written (Claude Fable 5.2, the reviewing session), 2026-12-08. Note: `G4-conditions.md` at
`3381953`; range read `296197c..3381953`. Kept short at the author's request: I read the note
and the diffs that decide a verdict, and reran a small part on a fresh archive of `3381953`
on the Mac Mini (`G4-conditions-review-checks/recheck.sh` and its logs).

## Result: the conditions are done; nothing to redo

| Condition, or decision | Read | Rerun by me | Result |
|---|---|---|---|
| 2. Sites on the direct route | `core/dc/typecheck.py` (`term_sites`, `site_difference`) | my `route_mutants.py` on 54 scripts, 10,365 changed terms | every changed or missing proposition of a site is refused by both routes (1,378 of 1,378); the replay refuses and the kernel accepts one term, the known `beat_lattice` case, where the sites agree |
| 3. Sorts with brackets | `declaration_command`, `sort_to_command`, the certificate's lines | the same run, which has `lib/fol.fspy` | its statements are read; none accepted by one route only |
| 4. The reader as Lark | the note's account of the rule | `parser_fuzz.py --source grammar`, 150 s | 667,441 texts read alike, 1,604,789 refused by both, no difference |
| 5. Depth | the note | the cases of `module_checks.py` that ended the interpreter, and the lock and thread cases | all refused with a message; no process ended by a signal |
| 6. Wrong terms with every shadow run | `_typecheck_shadow`; the note's table by logic | — | as asked: 34,707 changed terms in `lj`, 1,682 in minimal logic; the `lj` fault is noticed by two terms; codes counted, not compared |
| Plan item 32 a (D-20) | `check.rs`, `quant` | Rust tests; the 98 certificates through the tool | as decided: a quantifier whose sort ends in `bool` or is `type` takes none of the four rules |
| Plan item 32 c (D-21) | `subst.rs` | the same | as decided: the quantifier's own names are among those a new name avoids |
| The stale tool on the Mac Mini | the note's table | — | accepted: every piece of evidence that used it was run again on a clean build with the same result, and builds are now keyed to the sources |

I did not run the mutation tool, the full corpus, the generator, the whole suite or the full
comparison of the two routes again; I take the note's numbers for those.

## Remarks, none a condition

1. **Two more terms where the replay is the one at fault** (`t_dne.fspy`, `seq_mcs_closed.fspy`:
   a renamed variable in an `lj` argument, the rebuilt term differs at the variable's name).
   With the five of the `beat_lattice` kind that makes seven terms in 102,597 which the replay
   refuses although Fellowship accepts the steps. They are the replay's, not the kernel's.
   When the direct route becomes the default (M9) they stop mattering; until then they belong
   in the table of `route_mutants.py` as a known kind, as the note has them.
2. **The mutation tool makes no mutant of the two new conditions.** The four hand-made wrong
   checkers cover them and are caught. Keep `hand32.py` with the mutation run from now on: a
   count of 174 with nothing missed no longer says that these two lines are tested.
3. **Lark's choice between readings is not a stated rule** (the note, 2.3): the kernel's reader
   follows it on every text generated so far. If a text ever shows otherwise, it goes to
   DIVERGENCES for the author (plan item 29), not into a special case.
4. **`lib/division.fspy` does not load** (Fellowship refuses `minimal. lk.` on its first
   line). Older than this work. For the author: a task, if the script is meant to work.
5. **Plan item 33** (the audit is built once, on `main`; M8 plugs into it) came in at the
   author's request while this was under way. I have read it. It changes what G6 checks: the
   three checks of §7 as one kind of the general audit, and a public report body without the
   statement's text.

## For the G5 packet

As G4 review section 7, with the note's practice kept: clean builds keyed to the sources,
`route_mutants.py --lk-in-lj` and the statement that no mismatch log exists with every shadow
run, `hand32.py` beside the mutation table.
