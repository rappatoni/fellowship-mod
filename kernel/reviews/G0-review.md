# Gate G0 — review

AI-written by Claude Fable 5.2 (the planning model), 2026-12-06. Reviewed: commits
`4709883` (M0) and `71da334` (packet) on `kernel-rewrite`, against `main` at `49b8963`.

## Verdict: PASS WITH CONDITIONS

M0 does what the plan asks, and the packet's claims that I checked hold. M1 may start.
The conditions in section 4 are part of M1 and are checked at G1. Section 5 holds
decisions that belong to the author; none of them blocks M1. Section 6 amends the plan
(also appended to `kernel/PLAN.md` as section 15).

Terms used here: a *certificate* is one recorded proof attempt as a file (environment,
statement, the commands sent, what Fellowship answered); a *step trace* is the same
attempt command by command with the state Fellowship returned after each; a *refusal*
is a command Fellowship did not carry out, with its message.

## 1. What I checked, and how

| G0 criterion (PLAN section 9) | Check | Result |
|---|---|---|
| The recorder captures rejections and step traces; 20 certificates replayed by hand | My own script (`G0-review-checks/spot.py`), which does not use `replay_cert.py`: runs `fsp -ascii -c` on a certificate and reads Fellowship's printed output. First the 20 certificates the packet suggests, with two read by eye; then all 4,415 of `kernel/corpus-full/`. | 20 of 20, and 4,415 of 4,415: the final term is the recorded one, every recorded open site is in it (kind and side), the count of sites agrees, a `qed.` defines the theorem, and each of the 79 refusals comes at the recorded command with the recorded message. |
| Every fragment of PLAN section 6 has certificates; gaps named | Counted features over the full corpus myself (section 3). | Every fragment is present; several are too thin to test against. Gaps in section 3. |
| The backend refactor preserves behaviour (suite result identical) | Ran the whole suite twice myself (`pytest -n 6 -m "slow or not slow" tests`): on `main` with `main`'s bytecode `fsp` (`d330a75e…`), and on `kernel-rewrite` at `71da334` with the native reference `fsp` (`fd2f50b4…`). Compared per test (`G0-review-checks/compare_junit_outcomes.py`). Read the whole diff of `wrap/prover.py` against `wrap/backends/fellowship.py`. | `main`: 5310 passed, 10 failed, 105 skipped, 4 xfailed. Branch: 5313 passed, 10 failed, 105 skipped, 4 xfailed. The only differences are the 3 new recorder tests. The same 10 tests fail on both. The moved code is the old code; the two additions (`IncompleteReply`, the recorder hook) do not change what the session returns. |
| Scope of exporter fixes, decided with the author | Re-ran the export driver on six small failing certificates and read the exported files. | Classified (section 5.1); recommendation given; the author decides. |

Also checked:

- `kernel/PLAN.md` is the plan, unchanged.
- The reference `fsp` has the SHA-256 the packet states.
- The OCaml changes are only these: the path-copying patch in `core.ml` (a node is
  reused when its children are physically unchanged; no change of result), the
  `FSP_EXPORT_BATCH=1` branch in `interpreter.ml`, and the Makefile's default target.
  `tactics.ml` and `instructions.ml` are untouched.
- The two edited test files only follow the internals that moved; no assertion changed,
  no test was skipped or removed, `tests/slow_tests.txt` is unchanged.
- The recorder's two assumptions about Fellowship are right: it starts intuitionistic and
  not minimal (`core.ml:29-30`), and `discard all` resets the environment but not the logic.
- No script, test or wrapper module uses a step that decision 10 drops.
- `tasks.org`: the new tasks have OUTCOME and VERIFY; two tasks are DOING in the whole
  file; the two tasks closed carry evidence.
- Rocq 9.3.0 and Vampire 5.1.2 are installed.

Not re-measured: the baselines of packet section 6. I read the raw runs; they are
consistent with the summary. They are "today" figures, not claims about the kernel.

## 2. Findings about the work

1. **`replay_cert.py` checks less than its message says.** For a certificate with a
   refusal it only checks that the last state has *an* error, then reports "refused at
   the recorded step". It compares neither the step nor the message, and it skips the
   term and sites. My independent check confirms the corpus anyway, so the packet's
   figure stands, but the tool would not notice a refusal that moved.
2. **Attempts that go on after a refused step** (at least `22b8112e7fcdb4e3`,
   `c47bc66bca49318f`) cannot be replayed in compile mode, which stops at the first
   refusal. Their final term is therefore unchecked by either tool. The step traces hold
   the full sequence, so nothing is lost; the certificate's `expected-term` is just not
   reproducible by `fsp -c`.
3. **The closing `discard theorem.` of a certificate is a parse error in compile mode**
   (the parser allows it only at the top level of the interactive loop). The command
   `kernel/README.md` gives for replaying by hand therefore ends with "Parse error" on
   every accepted certificate. `build_corpus.py`'s docstring still says `fsp < FILE`,
   which the packet itself says does not work.
4. **Certificates do not carry the sequents of their sites** (hypotheses, conclusions,
   variables); only number, kind, side and proposition. The traces do. M3's test
   "identical sites and site sequents" has to read the traces, or the certificate format
   of SPEC Part E has to carry them (section 6, amendment 2).
5. **`ACDC_FSP` in `~/.zshenv`** (packet 9.1) is a real hazard for everything that
   follows: a differential test run against the wrong binary proves nothing. Condition 4.
6. The packet's deviations 1–6 are accepted. Recording one command at a time with full
   states is the right choice for a corpus.

## 3. Coverage: what the corpus lacks

Counted over the 4,415 attempts and the 62 refused top-level commands.

**Refusals are the weak side.** Only six distinct step refusals occur: "only one goal,
impossible to switch" (60), "neither in your hypothesis nor in your conclusion" (10),
"not trivial" (6), the referent refusal at `qed` (2), "Nothing to elim" (1), a parse
error (1). Never recorded, although the kernel must copy them:

- a name that is already taken ("A symbol named … is already defined", `tactics.ml:117`).
  This is the freshness condition of every binder rule, the one the checker's soundness
  depends on most;
- every sort refusal inside a proof: a witness of the wrong sort ("does not match the
  type"), "cannot be applied to", "is not a function", "is not a predicate", "is not a
  boolean", a cut formula that is not a proposition;
- "is not in your list of hypothesis", "is neither a proved theorem nor an axiom";
- "Nothing to do in minimal logic", the falsum eliminator refused in minimal logic;
- anything that intuitionistic logic refuses and classical logic accepts;
- at the top level: a logic switch after the first instruction, an instruction while a
  theorem is open ("Tut tut tut"), wrong argument counts.

**Thin or absent on the accepting side:**

| Feature | Attempts |
|---|---|
| intuitionistic logic, all | 20 (13 propositional, 7 minimal first-order) |
| minimal logic, all | 10 |
| subtraction in intuitionistic logic | 1 |
| `_T_` in intuitionistic or minimal logic | 0 (26 in classical) |
| a quantifier binding several names (`forall x,y:S`) | 0 |
| conjunction or disjunction in a proposition | 0 |
| a witness that is an application (`elim [f[c]]`) | 1; function symbols are declared in 15 |
| `idtac` | 0 |
| a hypothesis named like a theorem or axiom (shadowing) | not identifiable; assume 0 |
| an axiom declared twice under one name (silent replacement) | not identifiable; assume 0 |
| substitution that must rename a bound variable (the case of tasks.org:3165) | 0 known |

Well covered: classical propositional and first-order proofs and refutations, open sites
of both kinds, discourse referents (293), denials and `moxia` (2,538), affine binders
(1,553), type-check replays (1,647).

One certificate deserves a note: `6ab04fc0a3ae0e2f` is a term the wrapper sent that
Fellowship refused at `moxia alt2` because `exists z:iota, smiles z` is not literally
`exists x:iota, smiles x`. It is the corpus's own witness of the literal identity of
propositions (PLAN section 5), and belongs in `DIVERGENCES.org` as its example.

## 4. Conditions (part of M1, checked at G1)

1. **Refusal census.** For every refusal Fellowship can give to a command the kernel
   will accept as input (the steps `axiom`, `moxia`, `cut`, `elim` in all forms,
   `by default`, `idtac`, `next`, `prev`, `qed`; `declare`, `deny`, `theorem`,
   `antitheorem`, the logic switches, `discard`): a short script that provokes it, run
   through the recorder, so that a step trace exists. Table in SPEC Part D: message →
   source line → certificate id. A refusal that cannot be reached is listed with the
   reason. Start from `kernel/tools/fellowship-message-fragments.txt` and the `raise`
   sites of `tactics.ml`, `instructions.ml`, `core.ml`.
2. **Coverage of every rule in every logic.** The accepting and rejecting example the
   plan already requires for each rule of SPEC Part A and each step of Part B is
   recorded from Fellowship through the recorder (not written by hand as expected
   output) and added to the corpus, once in classical, once in intuitionistic and once
   in minimal logic wherever the rule exists there. The examples include every row of
   the table in section 3 above: several names under one quantifier, conjunction and
   disjunction as propositions, an application as witness, `idtac`, a hypothesis that
   shadows a theorem, an axiom declared twice, and for the rules where the conclusions
   are emptied in intuitionistic logic a pair that classical logic accepts and
   intuitionistic logic refuses (Peirce's law is one).
   The scripts live in `kernel/corpus-src/` and are run by `make kernel-corpus`.
3. **`replay_cert.py`** compares, for a refusal, the step and the message, and the term
   and sites before it; attempts that continue after a refusal are replayed over a
   session (not compile mode) or reported as "not replayed" in the count, not as OK. The
   closing `discard theorem.` is written so that the by-hand command of
   `kernel/README.md` ends cleanly (for example as a comment line); the `fsp < FILE`
   sentence is corrected.
4. **The reference binary is pinned.** `kernel/reference-fsp.sha256` holds the SHA-256;
   every tool under `kernel/tools/` and every later differential harness uses this
   checkout's `wrap/fellowship/fsp` whatever `ACDC_FSP` says (unless given `--fsp`),
   refuses to run if the hash differs, and prints the hash in its report. Each gate
   packet states the hash for every suite run.
5. **This review and the amendment to `kernel/PLAN.md` are committed unchanged** as the
   first commit of M1, together with `kernel/reviews/G0-review-checks/`.

## 5. For the author to decide (none blocks M1)

### 5.1 Scope of the fixes to Fellowship's Rocq exporter (needed by M4)

What the trial shows, after reading the exported files of six small failures:

| Class (of the 37 that fail with the header fix) | Cause | Whose fault | Fix |
|---|---|---|---|
| Header: no classical file compiles as exported (179 of 200) | `Implicit Arguments classic [P].` is not Rocq 9 syntax | exporter | one line of OCaml |
| `ex_intro` applied to 2 arguments in a pattern (5) | the pattern lacks the predicate argument | exporter | print `ex_intro _ x h`; a few lines |
| "has type … expected …" on first-order proofs (most of the 14) | existential introduction is printed with the witness already substituted into the predicate: `ex_intro (fun x => Pr c) c pr_c` for `exists x, Pr x` | exporter | print `ex_intro _ u t`, or the predicate before substitution; a few lines |
| "`thesis` has type P, expected `False`" on refutations (at least 6 of the 15) | a denied statement (`deny d : P`) is not exported at all, and a `moxia d` leaf is printed as the variable itself | exporter: it has no notion of a denial | none in OCaml: the audit's closing step declares each denial as an axiom `P -> false` and rewrites `moxia d` to the context that applies it |
| The remaining refutations (co-abstraction under `-`) and `match … with end` (3) | not analysed | unknown | analyse after the fixes above |

None of the failures I looked at points to a wrong proof accepted by Fellowship; all
are printing faults of an exporter that was never run against Rocq 9, or constructs it
never supported. With the header fix alone every propositional proof of the sample
compiles.

**Recommendation:** make the three small printing fixes in the exporter (header,
`ex_intro` pattern, existential introduction) and handle denials in the closing step.
These touch only `interpreter.ml` / `interpreter_proof_terms.ml`, not the proof-checking
code, which is what decision 4 allows. Re-run the trial in M4. Whatever still fails is
then listed with one smallest example per class and marked as an exporter fault or as a
suspected Fellowship fault; the Rocq check logs the known exporter classes as "export
not supported" instead of raising an alarm. Rewriting the exporter's treatment of
co-abstraction is not worth it for this purpose.

The alternative is to restrict the Rocq check to proofs and accept that refutations are
checked by Fellowship and Vampire only. I advise against it: refutations are half of
what AIDA checks, and the denial rewriting is cheap.

### 5.2 Three smaller points

- **A batch of two or more commands hangs over pipes** (packet 9.2), on `main` too,
  reached only with `FSP_QUIET_REPLAY=0` and batching on. It deserves a task in
  `tasks.org` on `main`, or the removal of the batch path. Not to be fixed on this
  branch.
- **Should `make test` pin the checkout's own `fsp`?** With `ACDC_FSP` set in
  `~/.zshenv`, every worktree's tests run against `main`'s binary. For this branch
  condition 4 covers the kernel's tools; whether `make test` itself should override the
  variable is a change to how every worktree behaves, so it is the author's call.
- **The native binary is tracked in git** (arm64 macOS, 2.2 MB, replacing the bytecode
  file). `make install` rebuilds it wherever OCaml is installed, so nothing breaks
  today, but a tracked machine-specific binary is a question for the merge (G7).

For information: the 10 tests that fail on `main` (6 in
`tests/minicourse/test_evaluation_course.py`, 1 in `test_sharing_course.py`, 3 in
`tests/test_unfold_exposure.py`) fail identically on the branch and are left alone
there; every later comparison is per test, so they do not hide anything.

## 6. Amendments to the plan (by its author; appended to `kernel/PLAN.md`, section 15)

1. **Vampire's check can be empty, and must say so.** Closing a term turns each open
   site into an axiom. A term that cuts an open proof of `A` against an open refutation
   of `A` — the ordinary shape of a debate — yields the axioms `A` and `A -> false`,
   from which everything follows. Vampire then confirms any statement. So the Vampire
   check first runs on the axioms alone; if they are refutable, its result for that
   certificate is "no information (site axioms contradict each other)", neither a
   confirmation nor an alarm. The Rocq check is not affected: it checks the term, not
   provability. (Applies to M4's TPTP writer and M8.)
2. **Certificate format (packet question 4).** SPEC Part E defines the kernel's own
   certificate: logic, declarations, statement and side, referents, the *explicit* term
   (every cut with its formula), the expected verdict, and the expected sites with their
   sequents. The Fellowship script and its step trace stay beside it under the same id,
   as the record of where the expectation came from. For an attempt the wrapper did not
   send as a term (a proof written step by step), the explicit term is built from the
   trace: Fellowship's final term gives the shape, the `cut (A) x` commands give the
   formulas. A converter `kernel/tools/trace_to_cert.py` does this in M1 and is tested
   by replaying the script.
3. **Site axioms leave out the site's conclusions** (as the trial's driver does). That is
   sound for the Rocq check. For Vampire it makes the axioms stronger than what the site
   offers, which amendment 1 already guards against.
4. **Section 8, "today".** The figures re-measured on the reference build replace the
   old ones as the baseline: 128.5 s for the k = 9 check with the wrapper's defaults
   (61.9 s with the pexpect fix), 330–351 µs per step, `make test` 159.6 s. The targets
   are unchanged. The 3,200-declaration measurement is taken on the reference build in
   M5, before the comparison is made.

## 7. Answers to the packet's open questions

1. Exporter scope: section 5.1; the author decides.
2. Task for the batch hang, and pinning in `make test`: section 5.2; the author decides.
3. The 10 failing tests: left as they are on this branch.
4. Certificate format: amendment 2.

## 8. For G1

G1 is the review that matters most. To prepare it, the M1 packet should give, for each
rule of SPEC Parts A and B, the OCaml lines it copies and the ids of its recorded
accepting and rejecting examples per logic, so that I can read rule, source and
Fellowship's actual answer side by side. I will bring adversarial certificates the
implementing model has not seen.
