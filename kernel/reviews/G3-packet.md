# Gate G3 packet: kernel M4 (first-order fragment, audit tools, triple verification)

AI-written by the implementing model (Claude Opus 5.5), 2026-12-07, for review at gate G3 of
`kernel/PLAN.md`. Branch `kernel-rewrite`, commits `31ed329` (the G2 review) to the commit of
this packet. The evidence is in `kernel/reviews/G3-evidence/`; its `README.md` says what each
file is and how it was made.

M3 and the G2 packet (`9cb131c`, `1696a0b`) were written by an agent from another provider
(OpenAI Codex, as their trailers say) while my usage limit was reached; this packet's range,
from the G2 review on, is mine. The G2 conditions concern partly that agent's code (`check.rs`,
the proof-term parser); the mutation run and the corpus checks below test it again.

## 1. Summary

- The six G2 conditions are done (section 2). The mutation run after M4 is identical to
  condition 1's: 174 mutants, 133 caught, none missed.
- M4 changed no rule of the checker: `aida-kernel` is the same as at `3977ecb`. The quantifier
  rules, first-order terms, sorts, Ξ, referents and the reader's resolution were built in M3
  (G2 review section 5: agreed). M4 added the audit's tools in `aida-elab` (closing, Fellowship
  steps, TPTP writer), the exporter fixes of plan item 12, and the tests.
- Full corpus (18,067 certificates): 18,048 agree with Fellowship, 11 listed divergences, 8
  outside the fragment, as at G2. The 2,590 first-order certificates: 2,584 agree, 6 listed
  divergences, none refused.
- Generator (condition 5): 40,000 seeds, half first-order, every mutation kind of the condition
  and of PLAN §6.3, 1,326 instances that rename a binder at an introduced variable and 846 at a
  witness; no disagreement with Fellowship.
- Triple verification of every accepted corpus certificate (18,055): the kernel accepts 18,051
  closings (4 cannot be stated: the G2 notice's case). Rocq confirms 17,861; 58 more compile
  only with a Rocq hint the exporter does not print; 131 fall in classes the exporter does not
  support; 1 is a listed divergence; none is suspect. Vampire confirms 11,805; in 6,219 the
  axioms contradict (no information); 27 are not first-order; no counter-model, nothing
  inconclusive.
- Export trial of G0, same driver, same 200 certificates, fixed exporter: 179 compile as
  exported (G0: 17; 162 with the header fix).
- Python suite on the Mac Mini with the new Fellowship build: 5,210 passed, the 10 failures of
  G0, nothing else.

## 2. The G2 conditions

| Condition | Where | Result |
|---|---|---|
| 1. Mutation run reaches the rules | `3e199b9`; again after M4: `G3-evidence/mutants-m4/` | 174 mutants: 133 caught, 0 missed, 3 timeouts, 38 not compiled; table below |
| 2. Reviewer's files committed unchanged | `31ed329` (amended to add the logs that `.gitignore`'s `*.log` held back; `tasks.org` had the hash before the amendment, `c15efbb`, now corrected), `56644d7` | `adversarial/terms/` (37 new), `pending/` (not run), README, `G2-review-checks/`, review, notice, plan items 19–23 |
| 3. Parser linear, growth check, nesting limit | `ce67214` | 80,000-binder chain 83 ms (was 7.9 s); `make kernel-growth`, four shapes, 5,000–40,000, within ±25 %; SPEC Part C: limit 100,000 levels; the benchmark term needs 162 |
| 4. Equality up to bound names | `e760847` | bound propositional symbols compared by binding; the review's three cases among the tests |
| 5. Generator for M4 | `89b3daa`, `cf4fcb3` (`kernel/tools/gen_fuzz.py`) | section 5.4 |
| 6. `tasks.org` | `3977ecb` | M3 `DONE` with the evidence of 1–4 |

Mutation table after M4 (caught / missed / timeout / not compiled), identical mutant by mutant
to condition 1's run:

| File | Result |
|---|---|
| `alpha.rs` | 45 / 0 / 0 / 0 |
| `check.rs` | 45 / 0 / 0 / 13 |
| `env.rs` | 7 / 0 / 0 / 0 |
| `infer.rs` | 14 / 0 / 2 / 4 |
| `store.rs` | 13 / 0 / 0 / 16 |
| `subst.rs` | 9 / 0 / 1 / 5 |

The 38 not compiled return `Default::default()` of a type without one; the 3 timeouts make a
loop endless (`Sigma::reset` with `>=` or `==`, `fresh_variant` with its test inverted).

The review's smaller points (2.6): SPEC F.5 now has the sentence on
`μx:P.<μx:P.<t:P:x>:P:x>` (checked: accepted strict; one wrapper deeper, read as a cut,
refused `Name_clash`); "`add_theorem` must refuse a statement with referents itself" is noted
on the M6 task; the Mac Mini copy that exists is named in section 4.

## 3. What M4 built

- **Rocq exporter, plan item 12** (`c39ceec`). In `wrap/fellowship/interpreter.ml` the header
  writes `Arguments classic {P}.`; in `interpreter_proof_terms.ml` an existential introduction
  is printed `ex_intro _ u t` and its pattern `ex_intro _ x h`. Fellowship stores the instance,
  with the witness already substituted (`tactics.ml:572-581`), so the predicate before
  substitution is not available to the printer; `_` lets Rocq take it from the expected type
  (one of the two fixes of G0 review 5.1). The proof-checking code is unchanged. Both builds
  are reproducible (unchanged sources give the old pins again) and replayed as recorded before
  pinning (`G3-evidence/fsp-m4/`): MacBook `4779fd96…`, Mac Mini `d34ee5bd…`. The pin file now
  has only these two; G0's `fd2f50b4…` and G1's `0e4c7aa2…` are no longer pinned (the logs of
  G0–G2 keep their hashes).
- **Closing** (`aida-elab/src/close.rs`, `aida-kernel close`; PLAN §7, G0 amendments 1 and 3).
  From an accepted certificate it writes a closed one, which the kernel then checks like any
  other (refused: "closing failed"). Each open site becomes a declared axiom stating its
  sequent: the site's first-order variables quantified, oldest outermost; its visible
  hypotheses as premises, oldest first; its proposition, or for a site on the left its
  proposition implying `false`; conclusions left out. A site on the right becomes
  `μk:P.<ax:A:v…*h…*k>`, a site on the left `μ'x:P.<ax:A:v…*h…*x*_F_>`. Each denial `d : P`
  becomes the axiom `den_d : P -> false`, and a leaf naming it (no visible conclusion of that
  name) `μ'y:P.<den_d:P->false:y*_F_>`. Each referent becomes a constant. A refutation `e` of
  `P` becomes the proof `λz:P.μk:false.<z:P:e>` of `P -> false`. An axiom declared twice keeps
  only the declaration in force (D-08). Where `_F_` is used in minimal logic, the closed
  certificate is in full logic and says so.
- **Fellowship steps** (`steps.rs`, `aida-kernel steps`): the script that builds an explicit
  term, one step of SPEC Part B per node, in printing order.
- **TPTP writer** (`tptp.rs`, `aida-kernel tptp [--axioms-only]`): TFF with sorts, typed
  symbols, declared axioms, denials negated, `A - B` as `A & ~B`, the statement as conjecture
  (negated for an antitheorem); refused with the reason when not first-order.
- `print.rs` prints propositions and sorts in the command language (`P[u]`); `cert.rs` has
  one loader shared by the checker and the three tools.
- Tools: `kernel/tools/triple_check.py` (section 6), `gen_fuzz.py` (5.4),
  `export_trial.py --ids` (7).
- Tests: `aida-elab/tests/audit_tools.rs` (the kernel accepts the closing of every accepted
  adversarial and committed corpus certificate, except the G2 notice's case; the steps and
  TPTP problem of a small first-order certificate); `reader.rs` (the command printer reads
  back).

## 4. Commands run

Machines: MacBook (Apple A18 Pro, macOS 27; Rocq 9.3.0, Vampire 5.1.2) and Mac Mini (Apple M4,
macOS 26.1, no Rocq or Vampire). The Mac Mini copy that stays: `~/Work/Uni/fellowship-mod-kernel`
(the tracked files of this packet's commit, synced after it, except `wrap/fellowship/fsp`, which
is the Mac Mini's pinned build; `kernel/corpus-full/` with certificates and traces).

| Command | Machine | Binaries | Result |
|---|---|---|---|
| `replay_cert.py --jobs 9` on the full corpus, session and compile mode; `run_corpus_src.py` | Mini | fsp `d34ee5bd…` | 18,067 OK (session); 13,488 OK, 4,579 not replayed, 0 failed (compile); 2,084 expectations, 0 unmet |
| `replay_cert.py` on the committed subset; `run_corpus_src.py` | MacBook | fsp `4779fd96…` | 703 OK; 2,084 expectations, 0 unmet |
| `make kernel-check` (clippy `-D warnings`, `cargo test`, adversarial terms, committed corpus, M3 properties) | MacBook | tree of this packet | all pass; 703: 684 agree, 11 listed divergences, 8 outside |
| `check_corpus.py` on the full corpus | Mini | kernel `bc76dc3e…` | 18,048 agree, 11 listed divergences, 8 outside |
| `aida-kernel check` and `close` on `adversarial/terms/*.cert` | MacBook | kernel `674e34ee…` | 55 of 55 as expected; 28 closings accepted strict (`adversarial-terms.md`) |
| `gen_fuzz.py --count 40000 --jobs 9` | Mini | kernel `bc76dc3e…`, fsp `d34ee5bd…` | 0 disagreements, 0 generator faults; 3 min 32 s |
| `cargo mutants -p aida-kernel -j 4 --timeout 60` (27.1.0), clean archive of `89b3daa` | Mini | — | 174: 133 caught, 0 missed, 3 timeouts, 38 not compiled; 2 min 49 s |
| `triple_check.py --jobs 3` (Vampire 10 s), then `--reclassify` | MacBook | kernel `674e34ee…`, fsp `4779fd96…` | section 6; 28 min 51 s |
| `export_trial.py --ids kernel/reviews/G0-export-trial/results.jsonl` | MacBook | fsp `4779fd96…` | section 7 |
| `pytest -q -n auto tests`, `ACDC_FSP` the checkout's fsp | Mini | fsp `d34ee5bd…` | 5,210 passed, the 10 failures of G0, 68 skipped, 4 xfailed; 77 s |

The kernel builds differ by machine only (the same commit `89b3daa` for the kernel's sources).

## 5. Differential statistics

### 5.1 Corpus

As at G2: of 18,067 certificates, 18,048 agree with Fellowship's verdict, sites and site
sequents, 11 are listed divergences, 8 are outside the fragment (`check-full-m4.log.gz`).

### 5.2 First-order certificates by source

The 2,590 first-order certificates of the full corpus by the source that first recorded them
(`first-order-by-source.md`; the triple columns count the 2,582 that the triple check selects):

| Source (first recorded) | Certificates | Agree | Listed divergence | Rocq confirmed | Vampire confirmed |
|---|---|---|---|---|---|
| the same attempts in the other logics | 1,826 | 1,826 | 0 | 1,761 | 1,317 |
| `tests/discourse/` (via `test_adequacy.py`) | 189 | 189 | 0 | 154 | 169 |
| `tests/test_*referents*.py`, `test_discourse*.py` | 153 | 153 | 0 | 149 | 133 |
| `tests/minicourse/` | 82 | 82 | 0 | 77 | 71 |
| `kernel/corpus-src`, `adversarial/steps` | 78 | 72 | 6 | 58 | 68 |
| other `tests/test_*.py` | 71 | 71 | 0 | 71 | 58 |
| `tests/test_first_order*.py`, `test_fo_*.py` | 56 | 56 | 0 | 54 | 43 |
| `eval/literature3/` | 43 | 43 | 0 | 43 | 35 |
| `eval/literature4/` | 33 | 33 | 0 | 33 | 21 |
| `tests/first_order/` (via `test_adequacy.py`) | 29 | 29 | 0 | 29 | 25 |
| `tests/minicourse/` (via `test_adequacy.py`) | 14 | 14 | 0 | 14 | 10 |
| `eval/literature2/`, `literature/`, `tweety/`, `lib/`, `tests/import/`, unknown | 16 | 16 | 0 | 16 | 11 |
| all | 2,590 | 2,584 | 6 | 2,459 | 1,961 |

### 5.3 Reviewer's certificates

All 55 of `kernel/tests/adversarial/terms/` give their expected verdict; the closings of the 28
accepted ones are accepted strict (`adversarial-terms.md`, one line each).

### 5.4 Generator (condition 5)

`gen_fuzz.py` builds a statement, a term goal by goal and the Fellowship steps of exactly that
term; Fellowship's verdict is the expectation. Half the seeds are first-order (sorts `N`, `M`,
constants, a function, predicates, quantifiers; an atom is closed by a cut against a declared
universal axiom). Cut formulas are compound. Odd seeds apply one mutation: the kind is drawn
first among those that fit somewhere in the seed, then the place. A third of the first-order
statements have the shape `Q a:N, Q' b:N, φ(a, b)`, half of them under a third quantifier;
introduced variables often take the names of binders below them. A seed is in the family
"eigenvariable" when introducing a variable renames a binder, and "captured witness" when a
witness (or an axiom's instance) would be captured without renaming.

Seeds 0–39,999, by mutation kind and verdict (`generator/run.log` also has them by family):

| Mutation | Verdict (Fellowship = kernel) | Seeds |
|---|---|---|
| none | accepted strict | 20,798 |
| annotation changed | kernel `AnnotationMismatch` (Fellowship accepts: its steps carry no annotation) | 2,137 |
| conclusion dropped by `lj` | `Hyp_ccl_match` | 251 |
| `_F_` in minimal logic | `Minimal_undef` | 219 |
| binder named like a declared symbol | accepted strict 1,243; `Name_clash` 757; `Not_trivial` 94 | 2,094 |
| binder reuses a hypothesis's name | `Name_clash` | 729 |
| binder reuses a conclusion's name | `Name_clash` | 643 |
| binder left out (kernel must refuse) | kernel `AnnotationMismatch` 358, `ConstructorMismatch` 337, `Not_trivial` 431, `Hyp_ccl_match` 47 | 1,173 |
| leaf: missing name | `Hyp_ccl_match` | 2,687 |
| leaf: `_` | `Hyp_ccl_match` | 2,717 |
| leaf: another axiom or denial | `Not_trivial` | 2,686 |
| first-order binder reuses a variable or symbol in scope | `Name_clash` | 1,979 |
| witness of another sort | `Type_mismatch` | 1,887 |

Families: 20,000 propositional, 20,000 first-order; "eigenvariable" 1,326 (718 unmutated, all
accepted strict); "captured witness" 846 (459 unmutated, all accepted strict).

For a left-out binder Fellowship answered `Not_trivial` 713, `Need_args` 340, `Hyp_ccl_match`
51, `Undefined` 15, and accepted 54. In those 54 the child of the missing λ is a cut whose
conclusion is never used, so the same steps prove the goal; Fellowship's term then differs
from the certificate's only in the cut's annotation, and the kernel answers
`AnnotationMismatch` in all 54.

The M3 generator (`diff_fuzz.py`) with its four boundary families stays as it was.

## 6. Triple verification

`kernel/tools/triple_check.py` on the 18,055 accepted certificates of the full corpus (accepted,
not outside the fragment, not a divergence where the kernel refuses). For each: close it and
check the closing with the kernel; Fellowship replays the closed term's steps (compile mode),
`qed.`, `checkout proof term coq.`, `rocq compile`; Vampire on the axioms alone, then on the
conjecture. Tables: `triple/REPORT.org`; one line per certificate: `triple/results.jsonl.gz`;
the files of every certificate not confirmed by Rocq, or not closed, or not first-order:
`triple/unconfirmed/<id>/` (219).

| Closing | Certificates |
|---|---|
| accepted strict by the kernel | 18,051 |
| refused: a quantifier over `bool` left `p` unbound in a site | 4 |

The 4 are one statement in four logics, `forall p:bool, forall q:N, p` with an open site
(`02e2865058efa234`, `6437488fc7e75b85`, `9bfa4e7a309db7ab`, `dd8821da80f29251`). Fellowship's
substitution stops at the inner quantifier (the related case in D-07, the mechanism of the G2
notice), so the site's proposition is `p` with nothing binding it; the closing's axiom then
names an undeclared `p`, and the kernel refuses it (`Undefined`). They wait for the author's
decision on the notice.

| Rocq | Certificates |
|---|---|
| confirmed | 17,861 |
| confirmed only with Rocq's hint `Arguments ex_intro _ _ & _ _.` | 58 |
| export not supported: subtraction | 124 |
| export not supported: a variable named like an axiom (D-17) | 4 |
| export not supported: a constant used as a sort (D-05) | 2 |
| export not supported: `_` declared as a symbol (D-06) | 1 |
| Fellowship refuses the closed term: listed divergence D-16 | 1 |
| suspect (export or Fellowship) | 0 |

The classes, with the smallest example each (files in `triple/unconfirmed/`):

- **Hint only** (58): Rocq elaborates the arguments of `ex_intro _ u t` before the expected
  type and picks a constant predicate, e.g. `295309eb1137e9e8`, `exists x:N, P x -> P x` proved
  by `(c, λp.p)`: "has type `exists _ : N, P c -> P c` while it is expected to have type
  `exists x : N, P x -> P x`". With the hint (the predicate taken from the expected type
  first) all 58 compile. An exporter fault (question 4 below).
- **Subtraction** (124), three printing faults of the exporter, none a wrong proof:
  - `5f5680ad44cb067d`, `A -> (A - false)` by `λx:A.(_F_*x)`: the refutation half is printed
    `fun x1 => match x1 with end` with no type on `x1`; "matching with no clauses on a term
    unknown to have an empty inductive type" (58 certificates).
  - `61f9ade3d1e8cbc2`, refutation of `P - P` by `λk:P.k`: in `match z with (conj x1 k) => …`
    the command `<x1 | k>` is printed `x1` instead of `k x1` (the co-abstraction's bound
    conclusion, now a function `~P`, is not applied).
  - `77c04a8c0682e470`, refutation of `A - (B -> A)`: the same, `(fun b => a)` instead of
    `p (fun b => a)`; "The type of this term is a product while it is expected to be False".
  G0 review 5.1 judged rewriting the exporter's co-abstraction not worth it; they are logged
  as "export not supported".
- **D-17, D-05, D-06**: the exported file is not valid Rocq because of a listed divergence
  (a variable named like an axiom shadows it; a constant used as a sort; `Parameter _`).
- **D-16** (`8fbc73219d3c3823`, `forall c:N, forall a,a2:N, R a c` refuted with one site):
  instantiating `a` in the quantifier over `a,a2`, Fellowship captures (the divergence), so
  its goal at the site differs from the kernel's; the site axiom states the kernel's goal,
  does not close Fellowship's, and the replay ends with two goals open.

| Vampire | Certificates |
|---|---|
| confirmed (Theorem) | 11,805 |
| no information: the certificate's axioms and denials contradict | 2,444 |
| no information: they contradict with the site axioms | 3,775 |
| not first-order | 27 |
| counter-model or inconclusive | 0 |

Smallest examples: `1f57d6d69dc60a3c` denies `exists x:iota, true`, which contradicts in TPTP
because TFF takes every type to be non-empty (Fellowship needs a witness term, so a sort may
have none); `520505399cf777f8` has an open site `⊢ false`, whose axiom is `$false`. A
confirmation is still a necessary condition: the non-empty-domain semantics validates more.

Where Rocq did not confirm, Vampire: subtraction 124 (confirmed 82, no information 42); hint
only 58 (confirmed 44, no information 14); D-17 4 and D-06 1 confirmed; D-05 2 not
first-order; D-16 1 confirmed.

By logic (Rocq confirmed including the hint / Vampire confirmed / certificates): `lk` full
4,765 / 3,515 / 4,811; `lk` minimal 4,404 / 3,256 / 4,416; `lj` full 4,362 / 2,517 / 4,414;
`lj` minimal 4,388 / 2,517 / 4,414. Rocq's check of an `lj` export imports no classical axiom;
Vampire is classical, so for `lj` its confirmation is a necessary condition only. In minimal
logic 4,810 of 8,830 closings use `_F_` (a site on the left or a denial) and are stated in full
logic: the audit then confirms the statement, not that the proof avoids ex falso.

## 7. The export trial again (plan item 12)

G0's driver (`export_trial.py`, its prototype closing without denials) on exactly G0's 200
certificates (`export-trial-m4/`):

| | G0, as exported | G0, with the header fix | M4, as exported |
|---|---|---|---|
| compile in Rocq | 17 | 162 | 179 |

Of the 21 that do not compile with G0's driver (20 refused by Rocq, 1 stopped at the replay
as at G0): 13 use a denial, which that driver does not rewrite ("`thesis` has type P, expected
`False`" and its relatives; G0 review 5.1 gave this class to the closing step); 5 are the
subtraction class (one of them with a denial as well); 2 compile only with the `ex_intro`
hint. With the closing of section 3 the same 200 give 193 confirmed (the 13 and the replay
stop among them), 2 with the hint only, 5 subtraction.

## 8. Changes to DIVERGENCES

None. The triple check refers to D-05, D-06, D-07, D-08, D-16 and D-17 as they stand.

## 9. Deviations from the plan, with reasons

- **The closing is in Rust** (`aida-elab`), not in `wrap/audit/close.py` (PLAN §7). It needs
  the kernel's sites and sequents, and the kernel checks the result in the same process. M8's
  audit can call it through M5's binding instead of keeping a second closing.
- **The Fellowship leg** of the triple check replays the closed term's steps from
  `aida-kernel steps`, not through the wrapper's `InstructionsGenerationVisitor` (PLAN §7
  describes the audit after cut-over). Every certificate's recorded steps were replayed on the
  new build before pinning (section 4), which is the check of the recorded verdicts.
- **`ex_intro _ u t`** rather than the predicate before substitution: the stored term has the
  instance only (section 3); both are among G0 review 5.1's fixes.
- **The pin file** has only the two new builds; the earlier references are no longer pinned.
- **Generator in a new file** (`gen_fuzz.py`) beside `diff_fuzz.py`, which keeps M3's boundary
  families unchanged.

## 10. Open questions for the author

1. Plan item 21, the G2 notice (quantifiers over propositions or predicates): undecided. The
   kernel is unchanged for it; `adversarial/pending/` was not run; the 4 closings of section 6
   are its case.
2. Plan item 22: confirm the two decisions of G2 review 3.2 (the root wrapper of a rebuilt
   term; the eight `/\`, `\/` attempts marked outside the fragment).
3. G2 review 3.3: the wording of `Affine_first_order_binder`; a printer mode that reproduces
   Fellowship's printing.
4. **The `ex_intro` hint** (58 certificates). (a) The exporter's header also writes
   `Arguments ex_intro _ _ & _ _.`: a fourth printing change in `interpreter.ml`, beyond the
   three decided. (b) Leave them as "export not supported" (as now; the triple check reports
   them apart and confirms them with the hint). (c) Store the predicate before substitution at
   `tactics.ml:581`: outside the two files item 12 allows. My recommendation is (a).
5. **Subtraction** (124): keep as "export not supported" (G0 review 5.1), or fix the two
   printing faults of section 6 (a type on the binder; the application of the continuation)?
   I recommend keeping, as G0 advised: Vampire and the kernel cover them.
6. `kernel/HANDOFF.md` (the hand-off document for the other provider's agent, untracked):
   commit it as a record, or delete it?

## 11. For the reviewer

- Quantifier rules: `crates/aida-kernel/src/check.rs` (`quant` at 164; `LamFo` 302, `Pair` 314,
  `ConsFo` 355, `Destruct` 368); substitution and instance: `subst.rs` (`term_subst` 7,
  `fresh_variant` 23, `subst` 42, `inst` 105). Unchanged since G2.
- Capture and fresh-variable cases: the generator's families (5.4), the adversarial
  certificates `eigen-clash`, `eigen-escape`, `renaming-*`, `self-witness`, `witness-*`, and
  `adversarial/steps/08-bool-quantifier.fsp`.
- Every certificate not confirmed: `triple/unconfirmed/<id>/` (Rocq, closing, not
  first-order); the Vampire "no information" certificates are listed in
  `triple/results.jsonl.gz` and reproducible with `triple_check.py`.
- TPTP encoding on hand-made problems: `aida-kernel tptp FILE.cert` writes the problem of any
  certificate with no referents (close first with `aida-kernel close`); the encoding is in the
  module comment of `tptp.rs`.
