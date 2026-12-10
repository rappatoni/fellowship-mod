# Review of gate G2 (M2 syntax layer, M3 checker for the propositional fragment)

AI-written (Claude Fable 5.2, the reviewing session), 2026-12-07. Packet: `G2-packet.md` at
`1696a0b`; range reviewed `80ffb9d..1696a0b`. My scripts, probes and logs are in
`G2-review-checks/`; new certificates in `kernel/tests/adversarial/`.

## Verdict: PASS WITH CONDITIONS

The checker is right as far as I can establish: I read all of it against SPEC Part A and found
no rule that differs, 37 certificates it had never seen got the verdict I derived, and it is
linear in the size of the term. The conditions are about the evidence, not about a wrong rule:
the mutation run tested far less of the checker than its summary suggests, two first-order
conditions had no test at all, and the reader's parser is quadratic on chains of binders.
Conditions 1 to 4 are done before M4's own work and are checked at G3. One finding needs the
author (section 3).

## 1. What I did

| Duty (PLAN §9, G2) | Done | Result |
|---|---|---|
| Read the checker in full against SPEC | `aida-kernel/src` (1,199 lines), the reader's `elaborate.rs`, `cert.rs`, `root.rs` | no rule differs from A.4, A.5, A.6; findings in section 2 |
| Run `cargo mutants` myself, inspect survivors | Mac Mini, the packet's command, a fresh copy of `1696a0b` | reproduced: 121 caught, 104 did not compile, 3 timeouts, 0 missed; see 2.1 |
| Wrong checkers made by hand | 8, each run against the Rust tests, the reviewer's certificates, mine, the committed corpus | 6 caught by the committed checks, 2 by nothing committed; see 2.1 |
| Unseen adversarial certificates | 39 written; 9 also replayed in Fellowship | 37 as derived; 2 show the case of section 3 |
| Lints | workspace lints in `Cargo.toml`; the only `allow` is in a test file of the reader | as the plan asks; checker crate has no dependency |
| No test or expected verdict weakened | diff of `corpus-src` and `tests/adversarial` since G1; committed corpus at G1 against today's | only the directive lines item 16 allows, and two for D-16; of 659 attempts present in both corpora none changed its verdict; no ignored test |
| Linear growth | checker alone, three shapes, 5,000 to 160,000 binders in scope; text route, four shapes | checker linear; parser quadratic on binder chains; see 2.2 |
| G1 conditions 1–6 | SPEC and DIVERGENCES re-read; Makefile; certificate format | all done |
| ILTP licence (item 17) | the packet's report | read; keeping the translated scripts out of the committed subset is right |

Reviewer's certificates of G1 (`terms/`, 18): the packet's table is correct, and
`annotation-mismatch` (`refused ?`) got the kernel's own code `AnnotationMismatch`.

## 2. Findings

### 2.1 The mutation run tests little of the checker's rules

`check.rs` abbreviates its result type as `R<T>`. The mutation tool does not see through the
abbreviation and writes replacements that do not compile (`R::new()`, `R::from(())`): 79 of the
115 mutants of `check.rs` were never run (`G2-review-checks/mutants-unviable.txt`). Among them
is every mutant of the form "this check always succeeds" for `fresh`, `fresh1`, `cut_binder`,
`annotation`, `bin`, `quant`, `instance`, `witness`, `formula`, `leaf`, `term` and `ctx`. What
was run in `check.rs` are 36 changes of an operator or a match guard. "Zero missed" is true
and says little.

Second, the mutation run only runs the Rust tests. The committed corpus is checked by a Python
tool, so it does not count there.

To see what the checks do catch I made eight wrong checkers by hand
(`hand_mutants.py`, `hand_mutants.log`):

| Wrong checker | Rust tests | G1 certificates | Committed corpus | My new certificates |
|---|---|---|---|---|
| `t*e` keeps the conclusions in `lj` | caught | caught | caught (16) | — |
| binder of `λx:A.t` not checked for a taken name | caught | caught | — | caught |
| a leaf compared up to bound names | caught | caught | caught (1) | — |
| instance computed in the body, as Fellowship | caught | — | caught (2) | caught |
| co-abstraction keeps outer conclusions in `lj` | — | — | caught (3) | caught |
| proof side of a left cut keeps conclusions in `lj` | — | — | caught (16) | caught |
| binder of `λx:S.t`, `(x:S).e` not checked for a taken name | **—** | **—** | **—** | caught |
| sort of a witness not checked | **—** | **—** | **—** | caught |

The last two are the classical conditions on quantifier rules. Nothing committed tested them;
the corpus has refused steps for them but no refused term, and the generator makes no
first-order term. They belong to M4, but the code is in the tree now and the packet's summary
covers it. With my certificates in `terms/` (which the Rust tests read) all eight are caught.

### 2.2 The parser of proof terms is quadratic on a chain of binders

Checker alone, terms built in memory (`growth_checker.rs`, Mac Mini, five samples):

| Shape | 10,000 binders | 160,000 binders |
|---|---|---|
| `λx1:A.…λxn:A.x1` | 99 ns per node | 129 ns |
| nested cuts, n conclusions in scope | 57 ns | 70 ns |
| `λy1:N.…λyn:N.…`, n instances | 168 ns | 248 ns |

That is linear (the drift is memory, not the algorithm). The packet's own fixture stops at
2,045 nodes and nine names in scope; it shows the same.

Through `aida-kernel check` on text (`growth_text.py`, median of five):

| Shape | 5,000 | 10,000 | 20,000 | 40,000 | 80,000 |
|---|---|---|---|---|---|
| `λ` chain | 84 ms | 327 ms | 1.15 s | 4.45 s | 17.6 s |
| first-order `λ` chain | 82 ms | 306 ms | 1.17 s | 4.49 s | refused: nested too deeply |
| nested cuts | 5 ms | 9 ms | 16 ms | 32 ms | refused: nested too deeply |
| `a*a*…*k` | 6 ms | 10 ms | 18 ms | 35 ms | 74 ms |

Each doubling of a binder chain quadruples the time. The cause is in the reader
(`growth_stages.log`: parsing the term alone takes the whole time): `classify_term`
(`parser.rs:585`) calls `destruct_tail_len` at every `λ`, and that walks the rest of the
chain. The parser of propositions in command syntax is also more than linear on
`A -> A -> … -> A` (32, 90, 264 ms for 10,000, 20,000, 40,000). Neither matters for a verdict;
both matter for the targets of PLAN §8, where the text route must check 45,000 nodes in 0.2 s.
The nesting limit is a proper refusal, not a crash; it is not stated anywhere.

### 2.3 Equality up to bound names ignores bound propositional symbols

`alpha.rs` compares propositional symbols and heads of applications by name whatever binds
them: `forall p:bool, p` and `forall q:bool, p` count as equal. Only binder annotations are
compared this way, and the checker never uses an annotation for anything but this comparison
(it types every binder with the proposition at hand), so no wrong term passes. It should
still be right, or SPEC A.3 should say what it is.

### 2.4 Deep terms

The checker, the substitution, the comparison and the release of a term all recurse once per
level. The command-line tool runs on a 1 GB stack; a caller on an ordinary stack would end the
process at a few tens of thousands of levels. Nothing to do in M3. At G4 I check the binding
with a 100,000-node chain (PLAN §9); since `aida-kernel` may not take a dependency, the binding
has to supply the stack or the recursion has to go. `check_statement` also copies the whole
signature for every check, which will show in the declaration benchmark.

### 2.5 The generator

`diff_fuzz.py` is honest about what it does, and its oracle is Fellowship, not the kernel. Its
mutations are narrow: a leaf replaced (missing name, `_`, another axiom) or a binder renamed
to a declared symbol. It never changes an annotation, never uses a conclusion that `lj` has
dropped, never reuses the name of a hypothesis, and its cut formulas are atoms. The 256
"boundary cases" are four cases, each with 64 sets of names. PLAN §6.3 lists more.

### 2.6 Smaller points

- A caller's term `μx:P.<μx:P.<t:P:x>:P:x>` in `lk` is accepted because the outer cut is
  peeled first; unpeeled, the inner `x` would clash. Sound either way (the body proves `P`);
  worth one sentence in SPEC F.5.
- `check_statement` trusts the referents it is given. Fine while the certificate reader
  computes them; M6's `add_theorem` must refuse a statement with referents itself.
- The Mac Mini's project copy lacks the M3 sources; the packet's runs there used a temporary
  copy that is gone. The next packet should name a copy that still exists.

## 3. For the author

1. **A third case where Fellowship accepts a proof that does not follow**, copied by the
   kernel: a quantifier over a predicate or proposition is not instantiated under an inner
   quantifier. `G2-notice-predicate-variables.md` has the example, how far it reaches, and
   my recommendation (the kernel refuses the quantifier rules for such sorts). Nothing in
   AIDA's documents uses it. M4 does not wait for the decision.
2. **Two decisions the packet attributes to you**, taken in the implementer's session, which I
   cannot see: (a) a term rebuilt by Fellowship has its `thesis` wrapper verified and peeled
   even if the body uses a declared `thesis`, while a caller's term is peeled only when the
   binder is unused (SPEC F.5); (b) the eight recorded proofs that use a step for `/\` or `\/`
   keep Fellowship's verdict and are marked `fragment outside …` (SPEC E.1). I find both
   sound and would have recommended them. Please confirm, so that I can enter them in the
   plan as yours.
3. Still open from the packet, my recommendation in brackets: the wording of
   `Affine_first_order_binder` (accept the proposal); a printer mode that reproduces
   Fellowship's printing (yes, M7 needs it for the comparison).

## 4. Conditions

Done before M4's own work; each reported in the G3 packet with the commit.

1. **Mutation run that reaches the rules.** Spell the result types in `check.rs` so that the
   tool's replacements compile (or configure the tool to the same effect). Make the Rust tests
   check the committed corpus certificates as well (write the supplementary fields into the
   committed certificates instead of deriving them at check time, or read them the same way).
   Run again; every mutant that survives is killed by a test or explained. The G3 packet
   gives the numbers per file and the count that did not compile.
2. **My certificates.** Commit `kernel/tests/adversarial/terms/` (37 new),
   `kernel/tests/adversarial/pending/`, the README, `G2-review-checks/`, this review, the
   notice and plan items 19–23 unchanged.
3. **Parser.** Linear on chains of binders and on long implications; a text-route growth
   check for the four shapes of `growth_text.py` at 5,000 to 40,000, time per node within
   ±25 %, in `make kernel-check` or beside it. State the nesting limit in SPEC Part C; it must
   admit the 44,969-node benchmark term.
4. **Equality up to bound names**: bound propositional symbols and heads compared by binding,
   with a test (`forall p:bool, p` against `forall q:bool, p`: not equal; against
   `forall q:bool, q`: equal).
5. **Generator for M4** (checked at G3): mutations that change an annotation, use a conclusion
   dropped by `lj`, reuse a hypothesis's or conclusion's name, and leave out a binder;
   compound cut formulas; for the first-order fragment a reused variable, a witness of
   another sort, a witness that would be captured. Report boundary cases by case, not by
   repetition.
6. **`tasks.org`**: M3 is `DONE` when conditions 1 to 4 are done and recorded as evidence.

## 5. The packet's "implementation differences"

- Substitution and sort inference in the checker crate: agreed. The quantifier rules need
  them, they are trusted wherever they live, and the crate is under its limit.
- Quantifier rules and resolution already in M3: agreed. I read them now and found nothing
  beyond section 3; G3 reviews them again line by line with M4's tests.
- The printer's two extra parentheses, the generator in Python, scopes as a stack with an
  index: agreed.

## 6. What the G3 packet must contain

Besides PLAN §9: where each condition above was done; the result of every certificate in
`kernel/tests/adversarial/terms/`; the mutation table of condition 1 again after M4; the
generator's mutation kinds with counts per kind and verdict; the export trial and the
triple verification as tabulated results; the author's decision on section 3.1 if it has
been taken, and what was changed for it.
