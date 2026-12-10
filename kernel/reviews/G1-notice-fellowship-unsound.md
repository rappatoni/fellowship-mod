# Notice before gate G1: two cases where Fellowship accepts a wrong proof

AI-written (Claude Fable 5.2, the reviewing session), 2026-12-06, on the author's instruction
("tell opus, the new kernel should refuse these, make a task on main"). This is not the G1
review. It is sent before the M1 packet because it changes rules of SPEC Part A and Part B.
Commit it unchanged with the plan amendment (section 15, "From the preparation of G1") and
`G1-notice-checks/`.

## What was found

Reading `tactics.ml` for G1, I found two ways to make the reference prover accept a proof of a
statement that does not follow. Each script in `G1-notice-checks/` ends with `qed.` accepted
(`./run.sh FILE.fsp`), on this checkout's reference build and on `main`'s binary.

| Script | Fellowship proves | from |
|---|---|---|
| `underscore-forall-twice.fsp` | `forall x:N, forall y:N, R x y` | `ax : forall z:N, R z z` |
| `underscore-declared-constant.fsp` | `forall x:N, P x` | `declare _ : N`, `ax : P _` |
| `underscore-exists-left.fsp` | `exists w:N, P w - (Q w -> false)` | `exists x:N, P x` and `exists y:N, Q y` |
| `several-names-capture.fsp` | `forall a,x:N, R a x` | `ax : forall z:N, R z z` |

1. **The name `_` for a first-order variable.** `check_variable` (`tactics.ml:171-183`) leaves
   `_` out of the fresh-name test, which is right for a hypothesis or conclusion named `_`
   because those are never added to the goal. The quantifier steps still add `(_, sort)` to
   the goal's variables: right `forall` at `tactics.ml:530-541` (and `516-527` when the
   quantifier itself binds `_`), left `exists` at `604-618` (and `588-601`). Two variables that
   must differ then share the name `_`, and `_` can also be a declared constant.
2. **A quantifier binding several names.** On `forall a,x:N, B` the step `elim x.` computes
   `B[a:=x]` and binds the remaining names again (`tactics.ml:533-536`; `607-614` for left
   `exists`), so the goal is `forall x:N, R x x`: the new variable is captured.
   `check_variable [x]` does not look at the quantifier's own names, and `prop_subst`
   (`core.ml:331-353`) renames binders only at quantifier nodes inside what it is given.
   The witness forms (`elim [t]` at left `forall`, right `exists`, `tactics.ml:553-557`,
   `573-577`) capture in the same way; there the result is a weaker goal, not a wrong proof.

The recorded corpus does not touch either: `corpus-full` has no quantifier binding several
names and no first-order binder named `_`.

The plan's own seed (§5) copied both: `fresh(x)` lets `_` through at the first-order rules,
and the quantifier rules substitute in the body. Those lines are superseded.

## What the author decided

The new kernel refuses these proofs. This overrides decision 5 (exact copy) for these two
cases only. The task for the Fellowship in use is `aida-fellowship-eigenvariable-unsound` in
`main`'s `tasks.org` (not on this branch; do not copy it here).

## What changes in M1

**SPEC Part A (checker).**

- A first-order variable is never named `_`. The rules `λx:S.t` against `forall` and
  `(x:S).e` against `exists` refuse `x = _` with an error code of its own
  (`affine_first_order_binder` or a name of your choice), before any other test. `fresh(x)`
  keeps its exemption of `_` for the binders of propositions only (`μ`, `μ'`, `λx:A.t`,
  `λx:A.e`).
- All four quantifier rules instantiate the first name by substituting in the quantifier that
  remains, not in its body: against `Q n,ns:S, B` with `ns` not empty, the premise is about
  `(Q ns:S, B)[n:=u]`, where the substitution is Fellowship's (`core.ml:331-353`) applied to
  that node, so a name of `ns` that occurs in `u` is renamed (`x`, `x2`, `x3`, … as that
  function chooses). With `ns` empty nothing changes. A quantifier binding several names then
  behaves exactly as the nested quantifiers do in Fellowship today
  (`forall a:N, forall x:N, R a x` with `elim x.` already gives `forall x2:N, R x x2`).
  The wrong proof of `several-names-capture.fsp` is then refused at its last `axiom`
  ("This is not trivial"), not at `elim x.`.

**SPEC Part B (proof steps).** The same two changes, read from the goal: `elim _.` on a right
`forall` or left `exists`, and `elim.` on such a goal whose quantifier binds `_`, are refused;
the goals after `elim x.` and `elim [t].` on a quantifier binding several names are those of
the rule above.

**DIVERGENCES.** One entry per case, marked *decided by the author 2026-12-06: the kernel is
stricter*, with the scripts as minimal examples, the kernel's verdict (rejected, with the
code) and Fellowship's (accepted). For the second case the entry also says where the kernel's
goal text differs from Fellowship's without a verdict changing (the witness forms).

**Corpus sources.** Add the four scripts to `kernel/corpus-src/` as recorded traces of what
Fellowship does, with the expected kernel verdict stated as different. They are the first
members of a class the comparison tools need: "listed divergence", which is neither a kernel
bug nor a mismatch to fix (PLAN §6.3 triage, §4.4 shadow runs). Say in SPEC Part E how a
certificate carries that mark.

**Generators (M3, M4).** Keep generating both cases; expect kernel = rejected where
Fellowship = accepted, and count them under the divergence, not as disagreements.

## What I ask you to do beyond the two cases

Rule 10 of the plan ("Fellowship accepts something that looks logically invalid: stop and
report") stays as it is. Both holes have the same shape: a test that exempts a name, or a
substitution applied to a part of a node. While completing Part A, look for further members
of that shape and report them in the M1 packet under their own heading, found or not. I will
do the same at G1 with certificates you have not seen.

Not changed: the wrapper. `PQuant.instantiate` (`core/ac/prop.py:510`) mirrors Fellowship's
capture on purpose and belongs to the task on `main`.
