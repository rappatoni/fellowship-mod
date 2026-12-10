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

## `terms/` — certificates added at gate G2

37 further certificates, written before reading the implementation's tests and run for the
first time at G2 (`kernel/reviews/G2-review-checks/unseen_certificates.py` writes them; the
kernel at `1696a0b` answers all 37 as expected). Terms are given without a statement wrapper
(caller origin, SPEC F.5), so paths start at the body. Ground truth: my derivation from SPEC
Part A; for the starred ones also Fellowship, step by step
(`kernel/reviews/G2-review-checks/fellowship/`).

| Certificates | What they test |
|---|---|
| `colam-outer-lj`\*, `colam-outer-lk`\*, `colam-own` | the co-abstraction drops the outer conclusions in `lj` and keeps its own binder |
| `mutilde-term-outer-lj`\*, `mutilde-term-outer-lk`\* | the proof side of a left cut loses the conclusions in `lj` |
| `sub-denial-axiom`, `sub-swapped` | `e*t`: a denial and an axiom; the operands the wrong way round |
| `eigen-escape`, `eigen-clash` | the variable of `(x:S).e` must be new, and the instance uses it |
| `witness-out-of-scope`, `formula-out-of-scope`, `scope-ok` | a first-order variable used outside its binder (as witness, in a cut formula) |
| `renaming-lk`, `renaming-lj`\*, `renaming-wrong-annotation`, `renaming-capture-claim` | a witness named like a bound variable: the binder is renamed (`y2`) |
| `repeated-name` | `forall x,x:N` instantiates like `forall x:N, forall x:N` (Fellowship's goal differs: D-16) |
| `referent-not-strict` | a closed proof about a discourse referent is accepted, not strict |
| `underscore-theorem`\*, `underscore-declared` | a theorem named `_`; `_` declared as a symbol (D-06) |
| `hidden-theorem`, `affine-keeps-theorem`, `variable-named-as-theorem`, `binder-named-as-sort` | which names a binder may take and what it hides (D-04, D-17) |
| `negation-spellings`, `negation-annotation` | `~A` and `A -> false` are one proposition, in statements and annotations |
| `pair-against-forall`, `true-against-false`, `false-against-true`, `binder-sort` | a constructor against the wrong proposition; a binder of another sort |
| `anti-full`, `anti-minimal` | `_F_` under `t*e`, refused in minimal logic at path 2 |
| `witness-function`, `witness-not-a-function`, `witness-other-sort`, `witness-applied`, `self-witness` | sorts of witnesses; a witness that contains the variable it replaces |

## `terms/` — certificates added at gate G3

40 further certificates on capture and the fresh-variable conditions
(`kernel/reviews/G3-review-checks/g3_certificates.py` writes them and prints the table of
results, `g3_certificates.log`; the kernel at `cc6f0cf` answers all 40 as expected). Ground
truth: my derivation from SPEC A.3 to A.5. Every accepted one was also closed and sent through
Fellowship, Rocq and Vampire; for every refused one Vampire was asked whether the statement
follows at all (the log says which wrong proofs are of statements that do not follow).

| Certificates | What they test |
|---|---|
| `rename-first-variant`, `rename-not-another-variant`, `rename-variant-taken`, `rename-variant-in-the-witness`, `rename-variant-in-the-witness-captured` | the name a renamed binder gets (`x2`, `x3`, …): not free in the body, not a name of the term put in; a leaf is compared literally |
| `several-names-capture`, `several-names-capture-same-variable`, `several-names-order`, `several-names-order-swapped`, `exists-several-names`, `exists-several-names-swapped` | a quantifier over several names is instantiated name by name, without capture (D-16) |
| `witness-renames-inner-binder`, `witness-captured-claim`, `witness-captured-annotation`, `function-witness-renames`, `function-witness-captured-claim` | a witness (a variable, a function applied to one) that an inner quantifier binds again |
| `inner-binder-of-same-name`, `inner-binder-substituted-claim`, `nested-same-name-instances`, `nested-same-name-wrong` | the substitution stops at a quantifier that binds the same name |
| `predicate-variable-instance` | instantiating `forall x:bool, x` is refused (D-07) |
| `variable-in-a-hypothesis`, `variable-in-a-hypothesis-renamed`, `two-witnesses-one-variable`, `two-witnesses-two-variables` | the classic wrong proofs: generalising over a variable a hypothesis mentions; one variable for two existentials |
| `variable-named-as-constant`, `variable-named-as-hypothesis`, `variable-named-as-conclusion`, `hypothesis-named-as-variable`, `variable-named-as-root-wrapper`, `affine-variable` | which names a first-order binder may take (D-15; SPEC F.5 for the root wrapper) |
| `two-variables-in-scope`, `variable-reused-in-a-sibling-scope`, `variable-used-after-its-scope` | a variable's scope ends with its binder: the name is free again, the variable is not a witness any more |
| `drinker-lk`, `drinker-lj` | `exists x, (P x -> forall y, P y)`: one term, accepted in `lk`, refused in `lj` |
| `closing-names-taken`, `closing-site-under-variables`, `closing-denial-and-conclusion-lj`, `closing-denial-and-conclusion-lk` | for the closing step of the audit: its fresh names; a site on the left under a variable; a name that is a denial and a conclusion |

## `pending/`

Certificates that wait for a decision of the author; see its README. None waits now: the
three of gates G2 and G3 (`predicate-alias`, `bool-alias`, `rename-own-unused-name`) were
decided on 2026-12-08 (plan item 32 a and c; D-20, D-21) and are in `terms/` with the verdict
`refused`.
