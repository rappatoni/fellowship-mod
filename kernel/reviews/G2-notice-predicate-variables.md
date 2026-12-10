# Notice at G2: a quantifier over a predicate or a proposition is not instantiated

AI-written (Claude Fable 5.2, the reviewing session), 2026-12-07. For the author's decision.
Found while reading the checker for gate G2. It is a third case of the kind reported in
`G1-notice-fellowship-unsound.md`: Fellowship accepts a proof of a statement that does not
follow, and the kernel at `1696a0b` copies it.

## What happens

Fellowship's substitution does not count a propositional symbol or the head of an application
as a free name (`prop_free`, `core.ml:308-314`; SPEC A.3). So a bound variable of sort `bool`
or `N -> bool` that occurs only under an inner quantifier is never replaced, neither when the
quantifier is introduced nor when it is used. After the outer quantifier is gone, the name in
the body refers to whatever declared symbol has that name.

```
declare N : type.
declare P : N -> bool.
declare ax : (forall y:N, P [y]).
theorem bad : (forall P:N->bool, forall y:N, P [y]).
elim Q.          (the goal is  forall y:N, P y  — P was not replaced by Q)
axiom ax.
qed.             (bad defined.)
```

`bad` says that every predicate holds of everything. It was proved from the fact that the one
declared predicate `P` does. The same with a proposition:
`declare p : bool. declare ax : (p). theorem bad : (forall p:bool, forall y:N, p).`
(`elim q. elim y. axiom ax. qed.`). Both run on the pinned Fellowship
(`G2-review-checks/fellowship/h1.fsp`, `h2.fsp`), and the kernel accepts both terms as strict
(`kernel/tests/adversarial/pending/`).

How far it reaches. Using `bad` does not replace `P` either, so inside Fellowship and inside
the kernel nothing new follows from it: the outer quantifier is simply ignored on both sides.
The harm is in what the statement says to a reader and to the other checkers of the audit:
Rocq would refuse the exported proof, and the statement is not first-order, so Vampire is
skipped. Where the variable occurs outside an inner quantifier, Fellowship ends the process
and the kernel already refuses (`Predicate_variable`, D-07). AIDA's own documents do not
quantify over propositions or predicates: in the full recorded corpus (18,067 attempts) the
only statements that do are the five written to record D-07.

G1 recorded the behaviour (`adversarial/steps/08-bool-quantifier.fsp`, SPEC A.3: "the goal
keeps a symbol no longer bound") but not that it lets a wrong statement through.

## Decision asked for

Recommended: **the kernel refuses to apply any of the four quantifier rules to a quantifier
whose sort ends in `bool` or is `type`**, with `Predicate_variable`. This is the test the
kernel already applies to discourse referents (`Referent_kind`: "a referent stands for an
individual or a function, not a proposition or a sort"). Such a quantifier can still be
written in a statement and proved or refuted by a variable. It becomes a decided entry of
DIVERGENCES (D-20), with the two pending certificates as its tests, and replaces the first
half of D-07.

The alternative is to keep Fellowship's behaviour as an entry of DIVERGENCES for G7. Then the
audit (M8) has to exclude such statements from the Rocq check, or it raises an alarm on them.

Until the author decides, the kernel stays as it is and M4 goes on; the change is a few lines
in `check.rs` (`quant`).

For `main`: the task `aida-fellowship-eigenvariable-unsound` could take this as a third case;
I have not edited `tasks.org` there.
