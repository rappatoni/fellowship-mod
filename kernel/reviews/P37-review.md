# Review of plan item 37 (the author's decisions on the differences, in the kernel)

AI-written (Claude Fable 5.2, the reviewing session), 2026-12-09, at the author's request.
Range `5324533..afd093d` (five commits). The whole diff outside the scripts was read; the
scripts were checked mechanically. Rerun by me on a fresh archive of `afd093d` on the Mac
Mini, with the Mini's pinned Fellowship (`24d0a5ae…`) and a module and command-line tool built
from the archive. Scripts, logs and my new certificates: `P37-review-checks/`.

## Verdict: PASS WITH CONDITIONS

The kernel does what the author decided, and I found no wrong acceptance. What the change
broke is around the kernel: the background audit now raises alarms on theorems that are right
by these decisions, and the comparison with Fellowship files a wrong kernel and a wrong step
engine under "D-01" instead of noticing them. Both were instruments the gates relied on. The
conditions restore them. The branch can be used and measured as it is; with the audit on, a
user can meet a false alarm (finding 1).

## What I did

| Check | Done by me | Result |
|---|---|---|
| The decided rules in the checker | 33 new certificates of mine (`new-certificates/`): sameness up to bound names and where it must fail (a swapped argument, a free name bound on one side, an inner name that shadows, another sort, another quantifier), several names against nested quantifiers, a denial and a hypothesis as the leaf; taken names, `_`, constants as sorts, quantifiers over `bool` and predicates | 32 give the verdict I expected; one does not (finding 5) |
| The four certificates of mine that the decisions supersede | read each against its decision | the new verdicts are right: two are accepted because the propositions differ in bound names only, two are refused because `_` is declared |
| The 98 earlier certificates, the corpus, the dual proofs | `check_adversarial.py`, `check_corpus.py`, `m3_properties.py` | 94 with their own verdict and the 4 superseded; 703 corpus certificates: 662 agree, 22 environments refused by decision, 11 listed, 8 outside the fragment. The 22 are predicted from the certificate's lines by a separate program, not taken from the kernel |
| The rules through a session | `session.py`, `session2.py` | `axiom` at a refutation goal and `moxia` at a proof goal are refused naming the other step; without a name a theorem (a denial) is found; a leaf that differs in a bound name closes the goal, a wrong one does not; a taken name, `_`, a constant as a sort and a quantifier over `bool` are refused; a hypothesis or variable named as a theorem is kept with a warning |
| The suite | whole suite with the slow tests, on the defaults and with all three switches compared | the ten known failures on both; no mismatch log; 575,772 commands the same |
| All scripts on both routes | `script_sweep.py` | 335 of 335 the same |
| The rewritten scripts | every changed line of the 282 changed script files | 1,306 lines, each differing only in `axiom` become `moxia` |
| Changed tests | the diff of the existing tests | none weakened: `axiom` become `moxia` at refutation goals; replacement of an axiom is now tested as refused; one expected failure is now expected on the Fellowship route only, since the kernel accepts the case |
| Speed | `m5_bench.py`, three runs | the 44,969-node term: 0.42 s direct, 72 s replayed, 0.028 s by the command-line tool: unchanged |
| Mutation run of the checker | `cargo mutants -p aida-kernel` | 194: 151 caught, 2 missed, 3 time-outs, 38 not compiled (finding 6) |
| The three wrong kernels of G6 | G6's script, the third adapted to the new leaf rule | two caught as before; the third is not caught by the comparison (finding 2) |
| The wrong step engine of G5 | a named `axiom` or `moxia` closes its goal whatever the name states | `qed` is still refused by the checker; the comparison no longer notices the engine (finding 2) |
| The audit on decided differences | three theorems through a session with the audit on (`audit_live.py`) | two false alarms (finding 1) |

Taken from the implementer's message: clippy; the step and declaration benchmarks; `make
test-fellowship`. Not read line by line: the SPEC's amended sections.

## Findings

1. **The audit raises an alarm on theorems that are right by the decisions.** Two cases, both
   through a session's own path with the audit on:
   - *A bound name differs* (D-01): `declare ax : (forall x:N, P [x])`, the theorem
     `forall y:N, P [y]` by `axiom ax`. The kernel accepts, as decided; Fellowship compares
     literally and refuses; the audit reports "an independent re-check disagreed" and writes
     an alarm (`audit-live-renamed.log`).
   - *Nested quantifiers printed as one* (D-02): an axiom written
     `forall a:N, forall x:N, R [a] [x]`, instantiated at a variable `x`; the proof uses
     literal sameness only, and Fellowship accepts it from the user's text
     (`nested-fellowship.log`). The certificate prints the axiom as `forall a,x:N, …`;
     Fellowship reads that as one quantifier over two names, captures the variable (D-16) and
     refuses: an alarm (`audit-live-nested.log`).
   In both, Rocq is then not asked, since Fellowship writes its file. `wrap/audit/` was not
   changed in this range. The suite holds one such term, so it stayed quiet.
2. **The comparison files a wrong kernel and a wrong engine under "D-01".** "Fellowship
   refuses as not trivial, the kernel accepts" is counted as the decided difference without
   looking at the two propositions (`core/dc/typecheck.py`, `wrap/backends/compare.py`).
   - The third wrong kernel of G6 (the leaf comparison always succeeds) accepts its witness
     (an axiom of `A` as a proof of `B`) and the comparison records no mismatch (`three.out`).
     At G6 and G7 it recorded one.
   - The wrong engine under the full comparison of the suite: no mismatch (G5: three). In 300
     random sequences it shows in nine seeds, each filed "D-01", none "differ"
     (`random-analysis.log`).
   The audit still catches the wrong kernel (Fellowship refuses, Vampire finds a
   counter-model). The class "D-02" is likewise given by the shape of the goal, not by what
   the step should produce.
3. **The random step sequences no longer say much.** With the right engine, 105 of 400 seeds
   are compared to their end (G7: 388): 245 stop at the first `axiom` or `moxia` on the wrong
   side, which the generator still writes. And 30 seeds end "differ" with nothing wrong:
   29 because a quantifier over several names directly inside another prints differently
   (`forall x,x:N, forall x,y:N, …` is `forall x,x,x,y:N, …` for the kernel, and the
   comparison's nested spelling does not match Fellowship's), one because a taken name
   refused at the top level is a note, where the comparison looks for an error. In a
   compared session each of these would be recorded as a mismatch.
4. **The README still shows `axiom` at refutation goals** (the quantifier example and the
   `tweety` example), so two of its examples are refused on the default route; it does not
   say that `axiom` and `moxia` are now tied to the side, and its sentence on what Rocq
   excludes names declarations the kernel now refuses. `docs/minicourses/minicourse-api.org`
   has such steps too. The way the scripts were found (run, change, run again) left no tool
   behind, and other branches and the author's own scripts need the same change.
5. **A quantifier over a family of sorts can be declared.** `declare ax : (forall F:N -> type,
   A).` is accepted, while the same statement as a theorem is refused by the rule
   (`new-certificates.log`). The environment refuses a quantifier whose sort *is* `type` or
   ends in `bool`; the rule refuses one whose sort *ends* in either. Harmless (the axiom can
   never be used), but not "nowhere" as decided.
6. **Lines the tests no longer reach.** The two missed mutants are in the part of the
   sameness test that handles several names in one quantifier, which no proposition of the
   checker has any more. The four hand-made wrong checkers of plan item 32 now pass all tests
   (`hand32.log`): the environment refuses those quantifiers before the rule is reached, and
   a quantifier has one name. I take all six to be without effect now; I have not proved it.
   The G6 script for the wrong kernels no longer applies to the changed line.
7. **A taken name is refused at `qed`, not at `theorem`**: the proof is written first, then
   refused (`session.log`). Fellowship's order; a remark.
8. **No task records this work.** `tasks.org` on the branch is unchanged in the range; the
   tasks for Fellowship are uncommitted edits in `main`'s working tree.

## Conditions

Reported in a note `kernel/reviews/P37-conditions.md`, with the evidence named.

1. Commit unchanged: this review and `P37-review-checks/`. My 33 certificates go into
   `kernel/tests/adversarial/terms/` unchanged and are held to their verdicts.
2. **No alarm on a decided difference** (finding 1). What is handed to Fellowship is written
   with one quantifier per name. A term that needs sameness up to bound names is either
   rewritten for Fellowship so that every leaf is literal (the renaming spelled out by the
   quantifier rules; then Fellowship and Rocq check it as before), or logged "not checked by
   Fellowship: bound names (D-01)" after the difference is confirmed as in condition 3,
   Vampire still asked. Tests: my two theorems through a session give no alarm; a wrong
   theorem still gives one.
3. **"D-01" and "D-02" by prediction** (finding 2), as G5 condition 3 asked for D-16: a step
   or a type check is filed there only if the two propositions at the refused leaf are the
   same up to bound names by the wrapper's own canonical form, and not literally. Evidence:
   the third wrong kernel recorded as a mismatch again; the wrong engine noticed in the suite
   and in random sequences.
4. **The random sequences work again** (finding 3): the generator writes the step for the
   goal's side (a wrong one now and then, to test the refusal); the nested print and the
   top-level refusals are compared rightly; 400 new seeds with the right engine, nine in ten
   to their end, none "differ".
5. **README** corrected (finding 4): the two examples, a short statement of the rule for
   `axiom` and `moxia`, the Rocq sentence; the passages of the minicourse given to the author
   as a list, not rewritten. The script-rewriting method kept as a tool under `kernel/tools/`,
   named in the README.
6. Finding 5: the environment and the rule use one test. Finding 6: the mutation table with
   the two missed explained or tested; `hand32.py` and G6's `build.py` brought up to date or
   retired with a reason.
7. `tasks.org` on the branch: a task for plan item 37 with OUTCOME, VERIFY and its evidence,
   `DONE` when 1 to 6 are done.

## For the author

1. **Until condition 2 is done**, a user of this branch with the audit on can meet a false
   alarm when a proof uses a renamed bound name or nested quantifiers. `ACDC_AUDIT=off`
   avoids it. Nothing wrong is accepted because of it.
2. **Fellowship is no longer the reference for every verdict.** By these decisions the kernel
   accepts terms Fellowship refuses (bound names) and refuses environments Fellowship
   accepts. For those, what checks the kernel is its own tests, Vampire, and Rocq only if
   condition 2 takes the rewriting way. I recommend that way.
3. **Your own scripts and other branches** (the demonstrator, IRIS, the uncommitted scripts in
   `main`) will be refused where they close a refutation goal with `axiom`: the message names
   `moxia`.
4. `main`'s working tree now holds two uncommitted sets of `tasks.org` edits (mine from
   earlier, the implementer's Fellowship tasks); both must be committed or stashed before a
   merge into `main`.
