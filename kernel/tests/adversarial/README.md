# Adversarial tests

AI-written (Claude Fable 5.2, the reviewing session), added at the gates of `kernel/PLAN.md`
(§6.5). Written without showing them to the implementing model beforehand. **Never change an
expected verdict or expectation here** (PLAN §10): if one looks wrong, say so in the next
packet and leave the file as it is.

## `steps/` — Fellowship scripts (gate G1)

In the format of `kernel/corpus-src/` (`kernel/tools/run_corpus_src.py RECORD_DIR
kernel/tests/adversarial/steps`). Every expectation is what the reference Fellowship answers:
11 runs, 98 expectations, 0 unmet on build `fd2f50b4…` (2026-12-06). They record behaviour
that SPEC Part B, Part C or DIVERGENCES did not state at G1. The proof-state engine (M7)
must reproduce the recorded states, or the difference must be an entry of DIVERGENCES decided
by the author.

| Script | What it shows |
|---|---|
| `01-late-logic-switch` | a refused logic switch inside a proof abandons the proof |
| `02-ignored-arguments` | four rules of `elim` accept any arguments |
| `03-delegated-goal-children` | goals made at a delegated goal are marked delegations, the term has obligation sites |
| `04-variable-order` | one term, two orders of the first-order variables |
| `05-hidden-denial` | a conclusion named like a denial hides it, also for `moxia` without a name |
| `06-thesis` | binders named `thesis`; the root wrapper's `thesis` cannot be referred to |
| `07-names` | what the lexer takes for a name |
| `08-bool-quantifier` | a `bool` variable under an inner quantifier is not substituted |
| `09-rebinding-in-lj` | a name dropped by intuitionistic logic can be bound again |

## `terms/` — certificates for the checker (gate G1, to be run from M3 on)

Hand-written in the format of SPEC E.1, with explicit terms (SPEC C.4). `verdict` is what the
checker must answer. For a refusal the code is the one the corresponding Fellowship step
gives; `refused ?` means the refusal is the checker's own and its code is fixed in M3.
Ground truth for each: the Fellowship step that builds (or refuses to build) the term.

| Certificate | Expected | Ground truth |
|---|---|---|
| `peirce-lk`, `peirce-lj` | accepted strict / refused `Hyp_ccl_match` (the conclusion `k` is not in scope in the term premise of `*`) | `corpus-src/rules/03-implication.fsp:peirce` |
| `rebinding-lj`, `rebinding-lk` | accepted strict / refused `Name_clash` | `steps/09-rebinding-in-lj.fsp:r1` |
| `formula-is-a-sort`, `formula-undeclared` | refused `Prop_kind` / `Undefined` | `cut (N) k.`, `cut (Q) k.` |
| `ex-falso-full`, `ex-falso-minimal` | accepted strict / refused `Minimal_undef` | `corpus-src/rules/05-constants.fsp:k3` |
| `annotation-mismatch` | refused `?` (binder annotated `B`, the statement says `A`) | none: Fellowship builds annotations itself |
| `bound-names-literal`, `bound-names-instantiated` | refused `Not_trivial` / accepted strict | `axiom ax.` at `forall y:N, P y` with `ax : forall x:N, P x`; then by instantiation |
| `denial-as-term`, `theorem-as-context` | refused `Hyp_ccl_match` | `corpus-src/rules/01-identity.fsp:r1`, `:r2` |
| `formula-agrees`, `formula-wrong-sides-agree`, `formula-left-out` | accepted strict / refused `Not_trivial` / accepted strict | `cut (A) k. axiom a. moxia d.`; the second states the formula `C` although both sides are about `A`: a checker that compares the two sides and ignores the formula accepts it wrongly; the third leaves the formula to the reader |
| `sites-lk`, `sites-lj` | accepted, with the sites given | `elim x. cut (A) k.`: in `lj` site 1.1.1 has no conclusion |
