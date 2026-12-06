# Gate G1 — review (M1: the specification)

AI-written by Claude Fable 5.2 (the reviewing session), 2026-12-06. Reviewed: commits
`a15f371` … `583f70f` on `kernel-rewrite`, `kernel/reviews/G1-packet.md`, `kernel/SPEC.org`,
`kernel/DIVERGENCES.org`.

## Verdict: PASS WITH CONDITIONS

Parts A and B agree, rule by rule, with what I had derived from `tactics.ml`, `core.ml`,
`instructions.ml`, `parser.mly` and `lexer.mll` before I read the specification. Amendment 7 is
applied as decided. The five conditions of G0 are met. I found no rule of Part A that would
make the checker accept a wrong term. What is missing is behaviour of the proof steps that
Part B does not state, one wrong definition in Part C, and three places where the text can be
read two ways. None of it changes a rule of the checker; all of it must be in the text before
the code that depends on it is written. M2 may start; the conditions of section 4 are done
first.

## 1. What I checked, and how

| Check | Result |
|---|---|
| Part A against the OCaml | Every row of A.4 and A.5 matches my own reading (notes made before the packet; `fresh`, `==`, the logic's dropping of conclusions, look-up order, the quantifier rules). Differences are findings 2.2, 2.6, 2.7. |
| Part B against the OCaml | Rows match; omissions are findings 2.3. |
| Amendment 7 | `fresh₁` and `inst` are as decided, used in all four quantifier rows of A and B; D-15, D-16 marked decided; the four scripts are in `corpus-src/divergences/` unchanged (compared with my copies); their certificates carry the kernel's verdict and Fellowship's. |
| Amendment 8 | The search is reported (packet section 5). I checked its two finds: D-17 is right; the repeated-name case is right (I re-derived `forall a2,a2:N, R a2 a` from `core.ml:343-353`). |
| Condition 1, 2 (census, rules) | Ran `tests/test_corpus_src_citations.py`, `test_trace_to_cert.py`, `test_recorder.py`: 171 passed. Read `census/09-logic`, `01-arguments`, `rules/07-sites`, `divergences/05`. Did not read all 28 scripts or the 113 rows of CENSUS.org one by one. |
| Condition 3 (`replay_cert.py`) | Tampered with a copy: changed the recorded message in the trace (session mode) and in the script (compile mode); both reported FAIL at the right step. |
| Condition 4 (pinned binary) | With `ACDC_FSP` pointing at `main`'s binary the tool ran this checkout's `fd2f50b4…` and said so. Read `reference.py`. |
| Condition 5 | `f1b2ba1` and `a15f371` hold my files unchanged; nothing in `kernel/reviews/G0-*` or the notice changed since. |
| Certificates through Fellowship, independently | My G0 script (`fsp -c`, Fellowship's printed output, not `replay_cert.py`), extended to compare each `.cert` with its `.fsp` (verdict against outcome, sites by number, kind, side and proposition, number of refused steps): the committed subset, 690 attempts, and the full corpus, 17,991, on the Mac Mini build `0e4c7aa2…`. 61 of 17,991 flagged, all of classes my script does not model: the standard-output warning of D-13 shifts my count of replies (55, minimal logic), an attempt that goes on after a refusal and is then proved (5), the crash of D-07 (1). No certificate disagrees with Fellowship. Script: `G1-review-checks/replay_g1.py`. |
| Changes outside `kernel/` | Recorder, three test files, Makefile, two benchmark scripts, `tasks.org`. No test weakened (no line removed from `tests/test_recorder.py`). |
| Probes of my own | 20 small scripts against the reference; the ones that show something are now `kernel/tests/adversarial/steps/` (98 expectations, all met). |

Not checked: `iltp.py` and its two decision procedures (unread; Fellowship agreed with every
refusal they predicted, which is evidence for them, not a review); the suite on the Mac Mini
(taken from the packet); that every cut formula in a `.cert` is the one of its `cut` step
(`trace_to_cert.py` asserts that removing the formulas gives Fellowship's term; the checker of
M3 is the real test).

## 2. Findings

### 2.1 Fellowship's unsound cases (before the packet)
Reported in the notice; handled by amendment 7. Nothing further. The plan's own §5 had copied
both; the specification does not.

### 2.2 The notation for dropped conclusions is used in two senses
A.4 writes the term premise of `μx:A'` as "conclusions `Δ↓,x:A` (`lk`: `Δ,x:A`; `lj`: none)":
here the binder is dropped with the rest. A.5 writes the premise of the co-abstraction as
"conclusions `Δ↓,x:A2`", and there the binder stays in `lj` (`tactics.ml:404-405`). Part B has
a third spelling (`x:B,Δ↓`). The rules are right once the glosses are read; an implementer
reading the table alone gets one of the two wrong. Write `(x:A,Δ)↓` for the first and
`x:A2,(Δ↓)` for the second, newest first as A.3 says, in A and B alike.

### 2.3 Behaviour of the steps that Part B does not state
Each is recorded in `kernel/tests/adversarial/steps/` with Fellowship's answers.

1. **A logic switch inside a proof abandons the proof** (`01-late-logic-switch`).
   `instructions.ml:120` answers the late switch with the idle state whatever the state was:
   the note is given, the theorem is no longer open, the next step gets "Where is the goal ?",
   and a new theorem can be opened and registered. Part D lists the note; nothing says the
   proof is gone. This needs a DIVERGENCES entry and the author's decision (copy, or refuse
   and keep the proof).
2. **Arguments that are ignored** (`02-ignored-arguments`). Left implication, right
   subtraction, right `true`, left `false`, and the two refusals `No_elim` and `Elim_coward`
   never look at their arguments: `elim foo bar.` is accepted. Part B has "—" under refusals
   but an engine written from it would as likely refuse.
3. **Goals made at a delegated goal** (`03-delegated-goal-children`). The new goals inherit
   the mark (payload: `kind delegation`), the term gets obligation sites (`\x:A.?1.1`). The
   checker reads the term and reports an obligation; the engine must show a delegation. Say
   which is which, say which of the two a certificate's `site` line carries (it must be the
   term's, or M3's comparison of sites fails on such attempts), and list it in DIVERGENCES:
   what a step at a delegated site should mean is a question about AIDA, not about Fellowship.
4. **The order of the first-order variables** (`04-variable-order`). `elim.` on
   `forall x,y:N` lists `x` before `y`; `elim x.` then `elim y.` lists `y` before `x`; the
   term is the same. D-02 mentions the first; Part B and E.1 do not. The variables of a site
   reported by the checker can be compared with a trace only as a set, or the tools need to
   know the checker's order.
5. **`moxia` and a hidden denial** (`05-hidden-denial`). A conclusion named like a denial
   hides it (stated for hypotheses and theorems in D-04, not here), and `moxia` without a
   name then fails although a denial of the statement exists, because it looks the denial up
   by its name again (`tactics.ml:309-315`). Also: "alphabetical order" of the denials is
   OCaml's string order (upper case before lower case).
6. **A `bool` variable under an inner quantifier** (`08-bool-quantifier`). No crash and no
   substitution: the goal keeps a symbol that is no longer bound. Add it to D-07.

### 2.4 Part C.1: the definition of a name is wrong
`lexer.mll:75-78`: a name is a letter followed by letters, digits and `_`, or the single
character `_`. The specification says `[a-zA-Z_][a-zA-Z0-9_']*`. So `x'` is a lexical error
and `_x` is two names (`07-names`). A referent is `?` or `!` followed by a letter, then
letters, digits, `_` (not "followed by a name": `?_` is refused). The parser of M2 is written
from this paragraph.

### 2.5 D-09 does not say what the kernel does with `~`
By F.3 the reader replaces `~A` by `A -> false`, so the kernel never has a goal written with
`~`. D-09 says the steps of `~` are "refused with a message". What happens is different, and
it is a difference in what is accepted: (a) Fellowship treats `~A` and `A -> false` as two
propositions (`axiom` between them is refused, D-01), the kernel as one; (b) at a goal the
user wrote as `~A`, `elim x.` is the implication step in the kernel and Fellowship's own
negation step (another term, new names `H1`, …) in Fellowship. The wrapper has replaced `~`
before sending since `b43d5f4`, so nothing the wrapper sends changes; state it for direct
input.

### 2.6 Part F: the reader
1. **Order of inference (F.1).** Identity is literal, so a formula synthesised from a term is
   right only up to the names of its bound variables: `<\x:N.t ‖ α>` with
   `α : forall z:N, P z` synthesises `forall x:N, P x` from the term side and the leaf is
   then refused. Take a variable leaf on either side first (its proposition is the only one
   that is forced literally), then synthesise. `λx:A.t` is "from the annotation *and its
   body*", not from the annotation.
2. **What makes a binder first-order (F.2).** "A sort of `sign` (and not a proposition)" is
   not Fellowship's criterion (D-05). Use A.7's: the annotation parses as a sort expression
   whose names are all in `sign` and none of sort `bool`.
3. **`x*e` cannot always be resolved by names (F.2, D-17).** A name can be a theorem and a
   first-order symbol at once: a first-order variable named like a theorem (D-17), or
   `declare c : N.` and `declare c : (A).` together (A.7 has no test between `sign` and
   `thms`). Fellowship prints `c*e` for both readings, and both can occur in one term. The
   reading is decided by the proposition being refuted (`->` or `forall`). Say that the
   reader resolves `*` and `λ` against the proposition at hand when it has one, and by names
   only otherwise, and list the rest in D-17.

### 2.7 Smaller points
- A.3, substitution: the fresh name also avoids the fresh names already chosen at the same
  node (`core.ml:349`).
- A.7: when the sort and a name are both wrong, the sort is reported (`instructions.ml:142-161`).
- C.3: a co-abstraction's body built with `*` is parenthesised (`core.ml:654-658`); a sort
  `(A->B)->C` prints with parentheses although it is written with brackets.
- C.2: a comment runs to the last `*)` of its line.
- E.1: the format has no line for comments; hand-written certificates need one.

### 2.8 The corpus has no refused terms
Fellowship never checks a term, so every `verdict` in the corpus is "accepted" except the four
divergence certificates (686 and 4 in the committed subset). The refusals are refusals of
steps, for the engine of M7. For the checker of M3 the negative side comes from three places
only: the comparison through the replay (`diff_fuzz.py`), the adversarial certificates, and the
terms the wrapper sent and Fellowship's replay refused. The last are in the certificates
(63 with a sent term in the subset, 3 of them with a refused step), but in the wrapper's
syntax (`<t||e>`, `|P|`, annotated leaves), which the kernel's text syntax cannot read (C.4).

## 3. The first adversarial tests

`kernel/tests/adversarial/` (README there): nine step scripts, 98 expectations, all met by the
reference; eighteen term certificates for M3. They were not shown beforehand. Expected
verdicts are not to be edited (PLAN §10).

## 4. Conditions (done before the code that depends on them; checked at G2)

1. **SPEC text**: findings 2.2, 2.3 (all six), 2.4, 2.6, 2.7. For 2.3.1 and 2.3.3 a
   DIVERGENCES entry each, as questions for the author; until decided, copy.
2. **DIVERGENCES**: D-09 rewritten as in 2.5; D-07 extended (2.3.6); D-04 or D-11 extended
   (2.3.5); D-17 extended (2.6.3).
3. **Adversarial steps in the corpus build**: `make kernel-corpus` runs
   `kernel/tests/adversarial/steps` with the corpus scripts; their traces are kept in the
   committed subset.
4. **Sent terms as checker tests (part of M3)**: `trace_to_cert.py` writes each sent term in
   the kernel's syntax with a verdict line of its own (accepted, or refused where the replay
   was refused), so the wrapper's refused terms test the checker.
5. **Site kind in certificates** (2.3.3): the `site` line carries the kind the term shows;
   check the attempts where the two differ.
6. Commit this review, `G1-review-checks/`, `kernel/tests/adversarial/` and the plan
   amendment unchanged, as the first commit after the gate.

## 5. Answers to the packet's questions

1. **Second pinned build**: accepted (the author's decision). My full replay ran on it. Any
   timing that is compared must come from one machine (plan §8); the baselines of M0 are the
   MacBook's.
2. **D-16, the repeated name**: copy Fellowship's substitution as it is. The formula is
   equivalent, and M2 tests the kernel's fresh names against Fellowship's. Stays a question
   in DIVERGENCES for G7.
3. **D-17**: do not refuse (decision 5; nothing wrong follows). The reader must handle it
   (2.6.3).
4. **Carried from G0**: still the author's (exporter scope, the batch hang, `make test` and
   `ACDC_FSP`, the tracked binary). New: the licence of the ILTP library has to be read
   before traces of translated ILTP problems are merged into `main`; I have not verified it.
5. **The checker's own codes**: M3, in SPEC Part D, before the checker is written; the
   certificate marked `refused ?` (`annotation-mismatch`) gets its code then.

## 6. Plan amendments (appended to `kernel/PLAN.md`, section 15)

- The corpus cannot test refusals of terms (2.8): M3's "identical verdicts" on the corpus is
  a test of acceptance and of site sequents; the refusals come from the replay comparison,
  the adversarial certificates and the sent terms (condition 4).
- Site variables are compared as sets (2.3.4); site kinds are the term's (2.3.3).
- G2 additionally checks the conditions above.

## 7. For the G2 packet

The table rule ↔ function ↔ tests of the plan; the result of every certificate in
`kernel/tests/adversarial/terms/`; the mutation run; and, for each condition of section 4,
where it was done.
