# Review of gate G3 (M4: first-order fragment, audit tools, triple verification)

AI-written (Claude Fable 5.2, the reviewing session), 2026-12-07. Packet: `G3-packet.md` at
`cc6f0cf`; range reviewed `31ed329..cc6f0cf`. My scripts and logs are in `G3-review-checks/`;
new certificates in `kernel/tests/adversarial/`.

## Verdict: PASS WITH CONDITIONS

The substitution and the four quantifier rules are as SPEC A.3 to A.5 state them; I found no
wrong rule and no wrong verdict. The six G2 conditions are done. The conditions below are
about the generator and the triple-check tool, and none of them waits for the author. Five
questions do wait for the author (section 3); M5 does not depend on them.

What I did not do: I did not run the triple check on all 18,055 certificates again (29
minutes on the MacBook, and the Mac Mini has no Rocq or Vampire yet). I checked its results
file, ran the tool on 20 certificates of my own, and read samples of every class. I read the
log of the Python suite and did not run it again.

## 1. What I did

| Duty (PLAN §9, G3; G2 review section 6) | Done | Result |
|---|---|---|
| Substitution and quantifier rules line by line | `subst.rs`, `check.rs` 164–190 and 302–379, `store.rs` (free names), `alpha.rs` (the change of condition 4) | as SPEC; `aida-kernel` unchanged since `3977ecb` (empty diff) |
| Adversarial suite for capture and fresh variables | 41 certificates, each derived by hand before running | 40 as derived; one I had derived wrongly and the kernel was right (a caller's root wrapper is peeled first, SPEC F.5; now `variable-named-as-root-wrapper`); one shows the case of 2.2 |
| Every certificate Rocq or Vampire did not confirm | the results file by class and Rocq message; samples read with the exported file | classes are as the packet says; see 2.3 |
| TPTP encoding on hand-made problems | 45 statements of known status through `aida-kernel tptp` and Vampire | 23 provable, 16 with a counter-model, 6 refused as not first-order: all as expected |
| Mutation run again | Mac Mini, a fresh copy of `cc6f0cf` | reproduced: 174 mutants, 133 caught, 0 missed, 3 timeouts, 38 not compiled |
| Wrong checkers made by hand | 19: the 8 of G2 and 11 in substitution, instance, quantifier rules and comparison | 17 caught by the committed tests, 2 only by the generator; see 2.1 |
| Text-route growth | `check_text_growth.py`, Mac Mini | linear, largest deviation 11.1 % |
| Full corpus | `check_corpus.py`, Mac Mini | reproduced: 18,048 agree, 11 listed divergences, 8 outside |
| Generator on seeds it has not seen | seeds 1,000,000–1,019,999 | 0 disagreements |
| Reviewer's certificates of G1 and G2 | `aida-kernel check` on the 55 | all as expected |
| Exporter patch | diff of `wrap/fellowship` | three printing changes in the two files item 12 allows; nothing else |
| G2 conditions 1–6 | section 4 | all done |

## 2. Findings

### 2.1 Two wrong checkers were caught by the generator only

`hand_mutants.py` makes 19 wrong checkers and runs the Rust tests (which now read the
reviewer's certificates and the committed corpus), the reviewer's certificates through the
command-line tool, and 3,000 seeds of the generator (`hand_mutants.log`).

| Wrong checker | Rust tests | Generator (disagreements in 3,000 seeds) |
|---|---|---|
| `t*e` keeps the conclusions in `lj` | caught | 0 |
| binder of `λx:A.t` not checked for a taken name | caught | 55 |
| a leaf compared up to bound names | caught | 0 |
| instance computed in the body, as Fellowship | caught | 0 |
| first-order binder not checked for a taken name | caught | 148 |
| co-abstraction keeps outer conclusions in `lj` | caught | 4 |
| proof side of a left cut keeps conclusions in `lj` | caught | 0 |
| sort of a witness not checked | caught | 137 |
| substitution never renames a binder | caught | 91 |
| the new name of a binder may be free in the body | caught | 0 |
| the new name of a binder may occur in the term put in | **not caught** | 37 |
| substitution goes under a binder of the same name | caught | 25 |
| substituting into a predicate variable does nothing | caught | 0 |
| substitution skips the argument of an application | caught | 341 |
| instance drops the quantifier's other names | caught | 0 |
| quantifier kind (`forall`/`exists`) not looked at | caught | 0 |
| sort on a variable's binder not compared | caught | 0 |
| a variable stays in scope after its binder | **not caught** | 33 |
| bound propositional symbols compared by name | caught | 0 |

The two that the committed tests missed are real faults: with the first a witness is
captured, with the second a variable can be used as a witness after its scope has ended. The
generator finds both, but it is not part of `make kernel-check`. Three of my new certificates
catch them (`rename-variant-in-the-witness`, `variable-reused-in-a-sibling-scope`,
`variable-used-after-its-scope`); with the 40 new certificates in `terms/` all 19 are caught
by the Rust tests (`hand_mutants_with_g3_certificates.log`).

The generator's zeros show what it does not vary. Its `lj` mutation uses a dropped conclusion
at one of the four places where conclusions are dropped. It has no quantifier over several
names. It never makes the first new name of a binder (`x2`) free in the body. Condition 2.

### 2.2 The kernel accepts a proof that Rocq refuses (statement true)

Fellowship's substitution may rename a captured binder to another name of the same
quantifier when that name is unused (D-16, "found while looking for further cases",
amendment 8): `forall a,a2:N, R a e` with `e := a` gives `forall a2,a2:N, R a2 a`. The kernel
copies this, and the specification says so. The result is equivalent to the right instance
(one of the two binders does nothing), but it is not the right instance. So the kernel
accepts `λa:N.⟨ax ‖ a*k⟩` as a proof of `forall a:N, forall a2,a2:N, R a2 a` from
`ax : forall e:N, forall a,a2:N, R a e`; Fellowship accepts it too; Rocq refuses the exported
proof ("cannot unify `R a0 a` and `R a2 a`"); Vampire confirms the statement
(`pending-triple.log`).

Nothing false becomes provable. But the audit would raise an alarm on such a certificate, and
it would be right about the proof. D-16 left the question open as one of goal text only; it is
more than that. The certificate is in `pending/` (`rename-own-unused-name`). For the author,
section 3.

### 2.3 The certificates Rocq or Vampire did not confirm

From `triple/results.jsonl.gz` (18,055 rows; counts as in the packet):

| Class | Certificates | What I checked | Finding |
|---|---|---|---|
| Rocq: hint only | 58 | the messages; my `drinker-lk` falls in the same class | Rocq picks a constant predicate for `ex_intro _ u t`; with the hint line all compile. A printing matter |
| Rocq: subtraction | 124 | all messages by form; four read with the exported file and the term | every one read is a correct proof printed wrongly: the conclusion bound by a co-abstraction is not applied (`h (ex_intro …)` printed as `ex_intro …`), or `fun x1 => match x1 with end` has no type |
| Rocq: D-17, D-05, D-06 | 7 | the messages | the exported file is not valid Rocq because of the listed divergence |
| Rocq: D-16 | 1 | the open goals Fellowship reports | Fellowship's goal at the site is the captured one; listed |
| Closing refused | 4 | the statement | the case of the G2 notice |
| Vampire: no information | 6,219 | the rule that decides it | Vampire first refutes the axioms alone; where it can, every statement follows from them, so an acceptance cannot be wrong about the statement, and nothing is learnt about the proof |
| Vampire: not first-order | 27 | the writer's refusals on six hand-made cases | refused for the stated reason |

No certificate is suspect. Three things about the tool and the method, for M8:

- **The subtraction class is decided by the certificate's text, after Rocq has refused.**
  `export_class` calls any refused certificate that contains a `-` "export not supported".
  A wrong proof in such a certificate would be filed there too. Subtraction is how AIDA
  states a necessary condition, so these certificates will not be rare. See section 3,
  question 4.
- **A third of the certificates get no information from Vampire** because their axioms,
  denials or site axioms contradict. Where only the whole set contradicts, the problem could
  be restricted to the axioms the term names; that set is often consistent. A suggestion for
  M8, not a condition.
- **In minimal logic 4,810 of 8,830 closings are checked in full logic** (a site on the left
  or a denial is closed with `_F_`). The packet says so; the audit's log must say so too.

Two defects of `triple_check.py` that I met: with a relative output folder Fellowship writes
the export elsewhere, and the tool then reports "Fellowship refuses the closed term" although
Fellowship printed "defined". Condition 3.

### 2.4 The TPTP writer

Read in full; 45 hand-made problems (`tptp_known.py`, `tptp_known.log`). They cover a bound
name that hides a constant, a repeated name, nested binders of one name, the order of
arguments of predicates and curried functions, two sorts, subtraction on both sides, denials,
antitheorems, an axiom declared twice, and the refusals. All as expected. Known and stated in
the packet: TFF sorts are non-empty, so Vampire proves `exists x:E, true` for a sort with no
term; that makes a confirmation weaker, never an alarm wrong.

### 2.5 The closing

Read in full (`close.rs`). It follows the checker's rules for which conclusions are visible,
so a name that is both a denial and a conclusion is rewritten only where it means the denial
(`closing-denial-and-conclusion-lj`); its fresh names avoid every name in the certificate
(`closing-names-taken`). The kernel checks the result, so a fault here ends as "closing
failed", not as a wrong confirmation, with one exception that is by design: a site's axiom
leaves out the conclusions in scope (G0 amendment 3), so it says more than the site's
sequent, and nothing in the audit would notice a checker that shows a site too many
conclusions. The checker's own tests cover that (the site lines of the corpus).

### 2.6 Smaller points

- The pending certificates of the G2 notice, sent through the tool: the kernel accepts both,
  Fellowship accepts both, Rocq refuses both, Vampire is skipped (`pending-triple.log`). This
  is what the notice predicted.
- `export_class` and the Rocq messages of D-17, D-05 and D-06 are a reason to answer the open
  questions of those entries at G7 with "the kernel refuses": each is a certificate the audit
  cannot check.
- The Opus session's packet names the machine copies; the Mac Mini's copy is a snapshot
  commit with modified files. For my runs I used a `git archive` of `cc6f0cf`.

## 3. For the author

None of these blocks M5. My recommendation is in brackets.

1. **New: a renamed binder and the other names of its quantifier** (2.2). Should the new name
   also avoid the quantifier's own names? [Yes. The kernel's instance is then the right one,
   Rocq agrees with the kernel, and the difference to Fellowship is a goal's text in a rare
   case, plus this one kind of proof that Fellowship accepts and the kernel then refuses.]
2. **Still open from G2**: quantifiers over propositions, predicates and sorts (plan item 21)
   [the kernel refuses the quantifier rules for them; Rocq now refuses both examples, as
   predicted]; the two decisions of plan item 22 [confirm]; the wording of
   `Affine_first_order_binder` [accept]; a printer mode that reproduces Fellowship's printing
   [yes].
3. **Packet question 4, the `ex_intro` hint** (58 certificates) [(a): one more line in the
   exporter's header. It changes no proof and removes a class of failures].
4. **Packet question 5, subtraction in the exporter** (124 certificates). The packet
   recommends leaving them unsupported, as my G0 review advised. [Fix the two printing
   faults. At G0 the class looked like a rewrite of the exporter; it is now two faults in
   one file, and leaving them means the Rocq check never sees a proof with a subtraction and
   the tool files every failure of such a certificate under "not supported".]
5. **Packet question 6, `kernel/HANDOFF.md`** [commit it as `kernel/reviews/HANDOFF-M3.md`:
   it records which agent wrote which part].

## 4. The G2 conditions

| Condition | Checked | Result |
|---|---|---|
| 1. Mutation run reaches the rules | rerun; the lists of caught and not compiled | done: the "always succeeds" mutants of `fresh`, `fresh1`, `cut_binder`, `annotation`, `witness`, `formula`, `leaf`, `term`, `ctx` are run and caught; the 13 of `check.rs` that do not compile are helpers whose result has no default value (`bin`, `quant`, `instance` among them; my hand-made checkers cover `quant` and `instance`) |
| 2. My files unchanged | `git diff 31ed329..cc6f0cf` on them: empty | done |
| 3. Parser linear, growth check, nesting limit | rerun on the Mac Mini; SPEC C.4 | done: four shapes within 11.1 %; limit 100,000 levels stated |
| 4. Equality up to bound names | the diff of `alpha.rs`; hand-made checker | done; the old behaviour is caught by the Rust tests |
| 5. Generator | its code and table; 20,000 further seeds; the hand-made checkers | done as asked; gaps in 2.1 |
| 6. `tasks.org` | read | M3 `DONE` with evidence, M4 `DOING` |

## 5. Conditions

1. **My files.** Commit unchanged: this review, `G3-review-checks/` (the logs too; `.gitignore`
   holds `*.log` back), the 40 new certificates in `kernel/tests/adversarial/terms/`,
   `pending/rename-own-unused-name.cert`, both READMEs, plan items 24–27. Before M5's own
   work.
2. **Generator.** (a) The `lj` mutation at each of the four places where conclusions are
   dropped (proof side of `μ`, of `μ'`, of `t*e`, the co-abstraction), counted per place.
   (b) Statements with a quantifier over several names, where no name of the quantifier is
   captured (so Fellowship remains the oracle). (c) Binders whose first new name is already
   free in the body. Evidence: 3,000 seeds give at least one disagreement for each of
   `lj-keeps-conclusions-in-t*e`, `mutilde-term-keeps-conclusions-lj`,
   `instance-drops-the-other-names` and `subst-variant-ignores-the-body` of `hand_mutants.py`,
   and none for the unchanged checker. In the G4 packet.
3. **Triple check.** Resolve the output folder to an absolute path; report a missing export
   as that, not as a refusal by Fellowship. When Rocq and Vampire are on the Mac Mini (the
   author asked for this on 2026-12-07), run the whole triple check there and give the tables
   beside the MacBook's; a difference is explained. In the G4 packet.
4. **`tasks.org`**: M4 is `DONE` when condition 1 is done, with this review as the gate's
   record; conditions 2 and 3 are noted on the M5 task.

## 6. The packet's deviations

- The closing in Rust, not in `wrap/audit/close.py`: agreed. The binding of M5 then has to
  offer it, and M8 uses that.
- The Fellowship leg replays the steps from `aida-kernel steps`: agreed for the triple check.
  For the audit (M8) the question is which translation is trusted less; decide it there.
- `ex_intro _ u t`, the pin file with the two new builds only, the generator in a new file:
  agreed.

## 7. What the G4 packet must contain

Besides PLAN §9 and plan item 23: where conditions 2 and 3 were done, with their evidence;
the result of every certificate in `kernel/tests/adversarial/terms/` (95) through the binding
as well as through the command-line tool; the mutation table again if `aida-kernel` changed;
the author's decisions on section 3 that have been taken, and what was changed for each.
