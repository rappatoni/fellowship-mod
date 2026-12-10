# P37 conditions

AI-written by Claude Opus 5.5 (the implementing session), 2026-12-10. The [review](P37-review.md)
passed plan item 37 with conditions; the [review of the conditions](P37-conditions-review.md) found
them done and recommended one fix, made in `4dad781`. Machine for the runs: the Mac Mini, pinned
Fellowship `24d0a5ae…`, sources of `cab5451` (run script and logs: `P37-conditions/mini/`).

1. **The review and its checks** are committed unchanged (`ada18b7`; its `.log` files, which
   `.gitignore` had left out, in `7f8ea7e`). The reviewer's 33 certificates are in
   `kernel/tests/adversarial/terms/` unchanged and held to their verdicts by
   `check_adversarial.py`: 127 with their own verdict, 4 superseded by a decision.

2. **No alarm on a decided difference.** What the audit hands to Fellowship is the certificate
   written for it, `aida_kernel.fellowship_certificate` (`aida-elab/src/literal.rs`, `e5528ad`):
   - every proposition printed with one quantifier per name (D-02); so are the closed certificate,
     the replay script and the term the replay reads;
   - for an accepted certificate, every annotation becomes the proposition the checker expects
     there (the checker binds that one anyway), and a leaf the same as the expected proposition
     only up to bound names is replaced by its η-expansion through the ∀, ∃ and → rules, so that
     every leaf is literal, the reviewer's recommended way. The kernel checks the rewritten term
     again, and a second pass confirms that nothing differs any more;
   - a difference below `/\`, `\/` or `-` cannot be spelled out (no rule, or lj hides the
     conclusion): the Fellowship check and Rocq are logged "not checked by Fellowship: bound names
     (D-01) …", inconclusive; the closing and Vampire still run;
   - a leaf that differs otherwise (only a wrong kernel accepts it) is left as it is, for
     Fellowship to refuse. Since `4dad781` this holds even when the sameness test itself is wrong
     (the conditions review): only two propositions with the same rule-less connective give
     "not checked". Unit test with a sameness test that always answers yes.

   Evidence: on the Mini the reviewer's two theorems through a session with the audit on
   (`audit_live.py`): both `agree`, the original replay accepted, Fellowship and Rocq confirmed,
   Vampire confirmed, no alarm, like the plain one (`mini/audit-live-*.log`). Tests:
   `aida-elab/tests/literal.rs` (each expansion, the refutation side, annotations, nested printing,
   the fallback, a wrong leaf; 783 reviewers' and corpus certificates rewritten with the kernel's
   verdict and sites); `tests/test_audit_kernel.py` (the two theorems confirmed, the conjunction
   case not checked by Fellowship). The wrong theorem still gives its alarm: the three wrong
   kernels below.

3. **D-01 and D-02 by prediction** (`8681a9a`):
   - a step is filed D-01 only when `axiom`/`moxia` is refused by Fellowship as not trivial,
     closed by the kernel, and what the step names (a hypothesis, else a theorem; a conclusion,
     else a denial; without a name any of them) states the focused goal's proposition up to bound
     names by the wrapper's canonical form. `Comparison` keeps the theorems and denials the
     commands register; in quiet mode the shadow backend asks the kernel alone for its full state
     before such a step (quiet off and on again, printing only);
   - D-02 only when `elim.` at a quantifier Fellowship holds over several names gives in Fellowship
     the body with every name taken (or, a name repeated, a refusal with the goal kept), and in
     the kernel the quantifier over the names after the first;
   - a type check is filed D-01 only when Fellowship, in a process of its own, accepts the
     kernel's certificate written for it (condition 2). That is Fellowship's judgement, not the
     wrapper's canonical form: Fellowship does not say which leaf it refused.

   Evidence on the Mini, all with the sources of `cab5451`. Each baseline used the module
   installed in the venv by `make kernel` at the start of the run; each mutant used a module built
   by `kernel/tools/wrong_kernels/build.py` from the same sources with its one change (the paths
   are in `mini/three.out`):
   - the three wrong kernels of G6 each give a shadow mismatch and an audit `diverge`; their
     baselines give neither (`mini/three.out`);
   - the wrong engine of G5: one mismatch in the whole suite under the full comparison
     (`axiom d__b.`, `mini/mismatch-engine.jsonl`; the review found none), and 34 of 300 random
     seeds end "differ" (`mini/engine-random.log`; the review: none, nine filed D-01). The
     conditions review on its own archive: one mismatch and 48 of 300.

4. **The random sequences work again** (`2d4710d`): the generator writes `axiom` at proof goals
   and `moxia` at refutation goals, the other in 1 of 100 to test its refusal; quantifiers over
   several names are rarer in the statements (a step on them ends the seed as D-02); the term's hash
   is compared on both terms written with one quantifier per name; a refusal at the top level is
   read from the notes (D-08); quiet replies leave out the kernel's D-04/D-17 warnings. With the
   right engine: seeds 2000:2400 on the MacBook 371 to their end, 41000:41400 on the Mini 367; none
   "differ" (`P37-conditions/random-right.log`, `mini/random-right.log`; the review: 105). The
   conditions review: 378 of 400.

5. **README** (`844af3d`): the quantifier and the tweety examples close their refutation goals
   with `moxia`; the rule for `axiom` and `moxia` is stated under `moxia`; the Rocq sentence says
   that the kernel now refuses to declare `_` and a constant as a sort; the audit paragraph says
   what Fellowship reads. **The tool** `kernel/tools/axiom_moxia.py` (`--write`) runs a script on
   the kernel backend past other errors and swaps each step refused for its side. On 27 sampled
   scripts as they were before plan item 37 it gives the scripts as committed
   (`P37-conditions/axiom-moxia-tool.txt`). **The minicourses:** I found no passage to list. The
   API minicourse's one step, `axiom nothing.`, stands at a proof goal, and its example gives its
   printed output on the kernel; the other minicourses write proofs as terms.

6. **One test for first-order quantifiers** (`92c6dfe`): the environment, the checker's rules and
   the step engine ask `aida_kernel::first_order_quantifier`; `declare ax : (forall F:N -> type,
   A).` is refused with `Predicate_variable` (the reviewer's certificate).
   **The mutation run** (`156acd1`): a unit test of a quantifier over several names (Fellowship's
   reading) kills the two missed mutants of `alpha.rs`; `cargo mutants` on `alpha.rs` on the Mini:
   45 mutants, 45 caught (`mini/mutants-alpha.log`). **The hand-made wrong checkers** are brought
   up to date in `kernel/tools/hand_mutants.py`: four caught; the rule's and the engine's own
   refusal of a quantifier that is not first-order are unreachable, since every proposition has
   passed `prop_sort`, which refuses first (`mini/hand-mutants.log`). **G6's builder** is
   `kernel/tools/wrong_kernels/`, the third on the new leaf line. The records in `G4-conditions`,
   `G5-evidence` and `G6-evidence` are left as they were.

7. **tasks.org** on the branch: `aida-kernel-divergence-decisions`, DONE with this note.

**Found on the way** (`924dbb5`): after a tool ends, the audit ends what is left of its process
group, and macOS answers EPERM for a group of zombies. The `PermissionError` turned a finished
Fellowship check into "not run", and one suite run on the Mini failed a test so. It is now
suppressed like `ProcessLookupError`, with a test.

**The whole picture on the Mini**:
- `make kernel-check` passes.
- The whole suite with the slow tests:

  | Route | Result |
  |---|---|
  | defaults | the ten known failures, with the fix above (the run before it had an eleventh, the EPERM) |
  | Fellowship | the ten |
  | all three switches compared | the ten; no mismatch log; 577,426 command replies the same; the suite's one D-01 term filed D-01 for its step and its type check |

- 335 of 335 scripts are the same on both routes.
- The benchmarks are unchanged: direct type check 0.43–0.46 s; replay 72.7–73.2 s on the second
  run (97 s on the first, which ran beside other work); 3,200 declarations 0.003 s in the kernel
  (`mini/bench*.log`).

`4dad781` came after these runs. It changes only what the rewriting does with a leaf that differs
otherwise than in bound names. The right kernel never produces such a leaf, so the runs stand for
it; its own test is the unit test above.

The author had `kernel-rewrite` merged at `afd093d` into a local branch `demonstrator`; that branch
needs a second merge to have these conditions. Nothing is pushed or merged; the merge into `main`
is the author's decision.
