# Gate G7 packet — M9 cut-over

AI-written by Claude Opus 5.5 (the implementing session), 2026-12-09.

Submitted for the final review (PLAN §9, Gate G7): the reviewer's reading, then the author's
decision on the merge. The work since G6 is `2923d7b..HEAD` on `kernel-rewrite`; nothing is
pushed and nothing is merged into `main`. M9 (`aida-kernel-cutover`) stays DOING until the
review.

## The duties at a glance

Machine: the Mac Mini (Apple M4, macOS 26.1), pinned Fellowship `24d0a5ae…`, the module built
by `make kernel`, `make kernel-check` passed. "The ten" are the ten failing tests of G6, the
same IDs on every backend (§10).

| Duty | Command | Result | Log |
|---|---|---|---|
| 34 (a) a recording completes from its proof state | `pytest tests/test_kernel_recording.py` in every suite below | passed (10 cases; commands counted at `dixi`: none replayed) | `G7-evidence/cutover/suite/` |
| 34 (b) a debate's session derives its environment | `pytest tests/test_debate_session.py -k KernelDerived` | no declaration replayed; the parent's order kept | `G7-evidence/derive/`, `G7-evidence/cutover/` |
| 34 (c) the term as a tree | `replay_engine.py kernel/corpus-full/traces --trees` | 301,268 trees equal to the reading of the printed term, 0 different | `G7-evidence/tree/replay-full.out` |
| 34 (c) no printed term read on a step's path | the suite under `kernel` with the guard in `tests/conftest.py` | 6,177 passed, the ten | `G7-evidence/tree/suite-kernel-last-line.txt` |
| 34 (d) switches per session | `pytest tests/test_session_settings.py` | a `fellowship` and a `kernel` session side by side, the same answers | `G7-evidence/settings/` |
| defaults switched | the whole suite with no switch set | 6,182 passed, the ten, 37 s | `G7-evidence/cutover/suite/suite-default-last-line.txt` |
| the Fellowship route stays tested | `ACDC_BACKEND=fellowship pytest …` (= `make test-fellowship`) | 6,182 passed, the ten | `…/suite-fellowship-last-line.txt` |
| the two routes compared | `ACDC_BACKEND=shadow pytest …` | 6,182 passed, the ten, no mismatch log | `…/suite-shadow-last-line.txt` |
| all scripts | `kernel/tools/script_sweep.py` | 335/335 the same on both routes | `…/suite/script-sweep.log` |
| installation without fsp, pexpect, lark | `G7-evidence/cutover/install/install-check.zsh` | a fresh venv with `acdc`, `aida-kernel`, `pip` only; scripts, a debate and a service check run; `--backend fellowship` refused naming what to build | `G7-evidence/cutover/install/` |
| G5's wrong engine, final commit | `G7-evidence/controls/controls.zsh` §1 | `qed` refused by the checker; 3 shadow mismatches, as at G5 | `G7-evidence/controls/logs/g5-*` |
| G6's three wrong kernels, final commit | `controls.zsh` §2 | each: one shadow mismatch and an audit alarm | `G7-evidence/controls/logs/g6-three/` |
| G6's wrong engine and checker together | `controls.zsh` §3 | wrong theorem stored, then an audit alarm; right module: no alarm | `G7-evidence/controls/logs/g6-path-*.log` |
| the two scripts of finding 3 | `G7-evidence/after/after.py` | Fellowship cannot finish their route sweep on the Mini; on the kernel each script runs in about 1 s | `G7-evidence/after/` |
| final benchmarks | `bench/kernel-2026-12/m5_bench.py`, `m6_bench.py`, `m7_bench.py`, `m9_tree_bench.py`, `make test` / `test-fellowship` five times | every PLAN §8 target met (§7) | `bench/kernel-2026-12/REPORT.org` (M9 final) |
| triple verification of the corpus | `kernel/tools/triple_check.py CLI kernel/corpus-full OUT --jobs 8` | 18,051 closed strict; Rocq 18,044 confirmed, 7 not checked by rule; Vampire 14,879 confirmed, none contradicting | `G7-evidence/triple/REPORT.org` |
| DIVERGENCES for the author | this packet, §9 | 23 entries: 8 decided by the author, 3 by the plan, 9 open questions, 3 of the interface | `kernel/DIVERGENCES.org` |
| the merge | `git merge-tree --write-tree main HEAD` | no conflict (main moved by `6e101a5`, `tasks.org` only) | §8 |

**Rerun first.** (1) The suite with no switch set, and with `ACDC_BACKEND=fellowship`: the
cut-over is the change of defaults, and these two runs are what the merge would change for
the author. (2) `controls.zsh` on a fresh archive: the three wrong kernels and the wrong engine
must still be caught after the defaults changed. (3) `install-check.zsh`: the claim that the
kernel works without fsp, pexpect and lark rests on it.

## 1. What came in since G6, and who wrote it

| Commit | Writer | What |
|---|---|---|
| `3eecfff` | Codex (GPT-6) | the G6 conditions (accepted in `G6-conditions-review.md`, committed unchanged in `751db08`) |
| `b20f9ec` | Codex | plan item 36 recorded as accepted for version 1; the author confirmed it to the reviewer and to me |
| `d09909f` | Codex, Gemini | 34 (a): a recording holds its proof state in a private engine session; `dixi` checks it with no step replayed |
| `751db08` | begun by Codex/Gemini (uncommitted), finished by me | 34 (b): `Env.derive`, `Kernel.session(env)` |
| `bae5057` | me | 34 (c): `aida-elab/src/tree.rs`, `Session.term_tree()`, the guard |
| `a85a31c` | me | 34 (d): the switches as settings of a session |
| `98a3f7c` | me | the cut-over |

The reviewer asked me to say where the other agents' work is not as I would have left it.
`d09909f`: I read the diff and found nothing to mend; its evidence stayed on the Mini
(`bench-out/m9/engine/final/`, cited in `tasks.org`), but `tests/test_kernel_recording.py` ran
in every suite since, on all three backends. The uncommitted 34 (b) work had two wrong test
assertions (a command counter that counted the parent's own command; a name the local
declaration needs, expected missing), one test comparing a spelling neither backend prints, and
two records of the same commands (`declarations` and `local_declarations`), of which the derived
path read only one, so a spec extended by hand lost its declarations (`tests/test_prefix.py`
failed); I made `declarations` the only record. The cut-over then found a fault of mine in it:
the derived session listed its declarations by name, so the direct type check's certificate
declared `Bird : iota -> bool` before `iota` (§2).

## 2. The cut-over

- **Defaults** (`wrap/kernel_env.SWITCHES`): backend `kernel`, parser `kernel`, type check
  `direct`; the audit was on already. On the `fellowship` and `shadow` backends the parser and
  the type check default to `lark` and `replay` (`FELLOWSHIP_ROUTE`), so `acdc --backend
  fellowship` is the old route whole. Outside a session the parser follows the same rule
  (`core/ac/syntax._default_route`).
- **Optional**: `pexpect` and `lark` are the extra `fellowship` (`pyproject.toml`) and are
  imported only on the Fellowship route (`wrap/backends/fellowship.py`, `core/ac/syntax.py`);
  `fsp` is looked for only there (`setup_prover`). Missing, `acdc` exits naming what to build or
  install. `make install` installs everything the suite tests; `make install-kernel` the kernel
  alone; `make test-fellowship` runs the suite on the Fellowship route.
- **Obsolete switches**: `ACDC_TIMEOUT`, `ACDC_GRACE`, `ACDC_TRANSPORT`, `FSP_BATCH_REPLAY`,
  `FSP_QUIET_REPLAY` are documented as the Fellowship route's (README, *Other environment
  variables*; `wrap/README.md`).
- **Documentation**: README (*The kernel and the Fellowship route*, requirements,
  installation, sessions, tests, layout), `wrap/README.md`, `core/README.md`,
  `docs/dui-integration.md` (a session on the kernel owns no process). The minicourses are not
  rewritten; their 71 passages that mention Fellowship are listed for the author in
  `G7-evidence/cutover/minicourse-passages.txt`.
- **What the change of defaults found.** Before changing them I ran the suite with the future
  defaults set by hand: eight failures beyond the ten (`probe-defaults-failed.txt`). Six were
  the declaration-order fault of 34 (b) (imports registered as debates: `test_extract`,
  `test_roundtrip`), mended with a test (`test_a_derived_session_keeps_the_parents_order`). One
  test expected the replay's artifact ("what Fellowship rebuilt") on the direct route, whose
  check prints "what the kernel reports"; it now expects the artifact of the session's route.
  One (`test_site_names.py::TestGrammar`) tests the reference grammar's own messages (Lark's
  token `REFNAME`) and runs on Lark, as before.

## 3. The suite and the scripts

On the cut-over commit (`G7-evidence/cutover/`): the whole suite with the slow tests, `pytest -n
auto -m "slow or not slow"`, 6,182 passed, 163 skipped, 4 xfailed and the ten failed, under the
defaults (37 s), on the Fellowship route (150 s) and under shadow (159 s, no mismatch log);
`script_sweep.py` 335/335 the same on the kernel route and the Fellowship route. Each deferral
had its own three-backend run before (`derive/`, `tree/`, `settings/`). The clean exit message
of `acdc` for a missing `fsp` was added after these runs; the installation check shows it.

## 4. The installation without fsp, pexpect and lark

`install-check.zsh`, offline: a wheel of `acdc` (setuptools from uv's cache) and of
`aida_kernel` (maturin) into a fresh venv of the project's interpreter, then run in a folder
outside the checkout with `PATH=/usr/bin:/bin` and `ACDC_FSP` unset. The venv holds `acdc`,
`aida-kernel` and `pip`; `import pexpect` and `import lark` fail; no `fsp`. A script with an
evaluation and a script with two debates (type-checked on the direct route) run; a service
check reports `ok` on backend `kernel`, parser `kernel`, route `direct`; `acdc --backend
fellowship` exits 1 with "Fellowship binary 'fsp' not found; the Fellowship route … needs it,
the kernel (the default) does not." The ADF solvers are the Mini's (`ADF_BDD_BIN`,
`BASS_BIN`): they are not Python packages.

## 5. The wrong engine of G5 and the three wrong kernels of G6, on the final commit

`controls.zsh` (`G7-evidence/controls/`) ran on a fresh `git archive` of `98a3f7c`, unpacked on
the Mini with the pinned `fsp` copied in; each module built by maturin into a folder of its own,
nothing installed. The patches are the reviewers' own (`G5-review-checks/g5.sh`,
`G6-evidence/mutants/build.py`, `G6-review-checks/g6.sh`), applied unchanged; their anchors
still match the sources.

- **Baseline**: the Rust tests pass; the 44 audit tests pass; the adversarial certificates
  give the recorded verdicts; the shadow suite 6,156 passed with the ten, no mismatch log. (26
  fewer than on the checkout: `test_fixture_census` lists the top-level fixtures with `git
  ls-files`, and the archive, unpacked inside the Mini's copy, is not tracked there; no test is
  lost.)
- **G5's wrong engine** (`axiom x` / `moxia x` close a goal whatever `x` proves): on the kernel
  backend the step is accepted and `qed` is refused by the checker ("The kernel refuses the
  proof: This is not trivial"), nothing stored (`g5-wrong-step.log`; the right engine refuses
  the step, `g5-right-step.log`). The shadow suite with this engine records 3 mismatches, the
  same three tests and commands as the G5 reviewer's run; two fail their tests (the 2 errors),
  the third is in a strict xfail.
- **G6's three wrong kernels** (the fresh-variable check removed; Δ↓ not applied in `lj`; `==`
  always equal): each accepts strict a term the baseline refuses (`Name_clash`, `Hyp_ccl_match`,
  `Not_trivial`), the shadow comparison records one mismatch for each, and the audit raises an
  alarm for each: "Fellowship refuses the original term; Fellowship refuses the closed term",
  with "Vampire finds a counter-model" for the classical two (`g6-three/`).
- **G6's wrong engine and wrong checker together**, a session on the kernel backend: the wrong
  theorem is stored, `qed` answers in 2.7 ms, the audit's verdict is `diverge` (Fellowship
  refuses the original and the closed term, Vampire finds a counter-model), one alarm, seen at
  the next session's look; the public body carries no statement text. With the right module,
  Rocq and Vampire off the PATH: `inconclusive`, "rocq missing; vampire missing", no alarm
  (`g6-path-*.log`).

## 6. The two scripts of finding 3

`eval/tweety/af/_dung_ex3_apx.fspy` and `eval/tweety/aspic_random_02.fspy` count as scripts
Fellowship cannot finish on the Mini: the first reached the 7,200-second limit of the route
sweep before a comparison, and on the second macOS ended `fsp` for memory (31.6 GB compressed;
G6 conditions note). What Fellowship cannot finish is the route sweep over them
(`route_mutants.py`: every unchanged and changed term replayed through Fellowship), not the
scripts: on the kernel route, the default now, each script runs to its end in about a second
(`G7-evidence/after/two-scripts.jsonl` and the two logs; `after.py` stops a child at 30 minutes or
8 GB, neither reached). The sweep's kernel side alone compares nothing, so the two stay without
a comparison of the routes.

## 7. Benchmarks and the triple verification

`bench/kernel-2026-12/REPORT.org`, section "M9: the final benchmarks", at the cut-over commit, five
runs per row (raw rows in `bench/kernel-2026-12/m9/`):

| PLAN §8 measure | Target | Final |
|---|---|---|
| type check of the 44,969-node term (k = 9) | ≤ 1 s in process; ≤ 0.2 s by the CLI | 0.425 s (the kernel's call 0.019 s; building the certificate in Python is the rest); 0.029 s by `aida-kernel check`; the replay through Fellowship 72.6 s |
| growth, k = 4 … 9 | time per node within ±25 % | 8.8–9.5 µs per node |
| one proof step, k = 8 replay | ≤ 20 µs, independent of term size | 15.4–16.4 µs for k = 4 … 8 |
| 3,200 declarations | ≤ 1 s | 0.191 s (Fellowship route 42.3 s) |
| `make test` | both backends, no regression | 24.1 s (kernel) against 138.1 s (Fellowship route) |

Equivalence is stated row by row there: both type-check routes accept every term; the pinned
Fellowship replays the step benchmark's commands with the same term hash, goals, focus,
messages and mode; every declaration run gives the same view. With the kernel's reader as the
parser, the tree of 34 (c) saves little time any more (0.011 against 0.012 s); its point is
that no printed term is read back.

Not separated: the Fellowship route's `make test` took 78.9 s at M7 (`d8bfc95`) and takes
138.1 s now. The suite has grown since by about 500 tests, most of them with the merge of
`main` (which also made stable labellings by BAss the default); I have not measured how much of
the difference the growth explains, and how much, if any, the Fellowship route itself.

**The triple verification of the whole corpus** (`G7-evidence/triple/`): `triple_check.py` on an
immutable copy of the release CLI (built from the final commit's crates), `kernel/corpus-full`,
`--jobs 8`. All 18,051 accepted certificates, each once: the closing strict for all; Rocq
confirmed 18,044, and 7 are not checked by Rocq by the stated rule (D-17 4, D-05 2, D-06 1);
Vampire confirmed 14,879, gave no information for 3,145 (the axioms the term names are
contradictory) and 27 are not first-order. No tool contradicts the kernel. Against G6: Rocq the
same; Vampire one more confirmation and one more "Unsatisfiable", and the two "no status" of G6
are gone; I have not looked into why.

## 8. The merge

`git diff --stat main...HEAD`: 3,901 files, +125,327 −564; outside `kernel/` 94 files, of
which `wrap`, `core`, `pres`, `tests`, `docs`, `Makefile`, `pyproject.toml` and `README.md`
make 60 (+5,291 −561); the rest of `kernel/` is the crates, the corpora and the reviews.
`main` has moved by one commit since the merge of `main` into `kernel-rewrite` (`8a4b09d`):
`6e101a5`, `tasks.org` only; `git merge-tree --write-tree main HEAD` merges without a conflict. The merge, and
whether to squash, is the author's decision.

## 9. DIVERGENCES, for the author's decisions

`kernel/DIVERGENCES.org` has the examples and where in Fellowship each comes from.

| | Behaviour of Fellowship | Version 1 | Status |
|---|---|---|---|
| D-15 | a first-order variable named `_` | refused | decided 2026-12-06 (amendment 7) |
| D-16 | instantiating a quantifier over several names captures | the kernel avoids capture | decided 2026-12-06 |
| D-18 | a logic switch inside a proof abandons it | the proof is kept | decided 2026-12-06 (item 13) |
| D-19 | goals made at a delegated goal: delegations in the payload, obligations in the term | obligations | decided 2026-12-06 (item 14) |
| D-20 | a quantifier over propositions, predicates or sorts | its rules refused | decided 2026-12-08 (item 32) |
| D-21 | a renamed binder may take another name of its quantifier | avoided | decided 2026-12-08 (item 32) |
| D-22 | the payload lists denials in an order of its own | by name | accepted at G5 (item 35 b) |
| D-23 | the text for people has a "Natural language" paragraph (and echoes declarations) | without them | accepted at G5 (item 35 b); the echo noted at M9 |
| D-07 | instantiating a predicate variable ends the process | refused with a message | by D-20 |
| D-09 | steps of `/\`, `\/`, `~` | refused (no such goals in the kernel) | by plan decision 9 |
| D-10 | steps not ported | refused with a message | by plan decision 10 |
| D-01 | identity of propositions is literal, bound names included | copied | open: identity up to renaming? |
| D-02 | a quantifier over several names is one node | copied | open: split them on reading? |
| D-03 | annotations on variable leaves are not compared | copied | open: refuse a wrong one? |
| D-04 | a hypothesis may take a theorem's name and hide it | copied | open: refuse the binder? |
| D-05 | sort expressions accept names that are not sorts | copied | open: only sorts of sort `type`? |
| D-06 | the affine name `_` can be declared | copied | open: refuse `declare _`? |
| D-08 | declarations replace silently | copied | open: refuse or report a taken name? |
| D-11 | `axiom` on the left does not look at denials | copied | open: one step from either side? |
| D-17 | a first-order variable may take a theorem's name | copied | open: refuse the binder? |
| D-12 | error, note or another error, depending on the state | copied | interface; no question asked |
| D-13 | the subtraction rule on the right warns in minimal logic | returned with the step | interface |
| D-14 | Fellowship starts in `lj` | no default; the wrapper sets the logic | interface |

Nine questions are open (D-01 to D-06, D-08, D-11, D-17). Version 1 copies Fellowship there
(decision 5), and the audit's Rocq check leaves out the certificates D-05, D-06 and D-17 make
unreadable to Rocq (plan item 26; 7 of 18,051 at G6).

## 10. Open questions kept for the author

- **`declaration_command` on `main`** (plan item 31 b; task `aida-declaration-sort-brackets`).
  Mended on `kernel-rewrite` (`39f9235`); on `main` a registered debate in an lk document that
  declares a symbol whose sort takes a function is still refused (tested read-only,
  `G4-conditions/registered-debate-main.log`). The merge brings the mend; nothing was changed on
  `main`.
- **`lib/division.fspy`** does not load. G4 named its first line; in fact `minimal. lk.` and the
  ten declarations pass, and line 15, `declare div_ax : (neq A zero) -> (eq B …)`, is a parse
  error at character 22, the `A` of `neq A zero`: in commands an application is written with
  brackets, `neq[A][zero]` (SPEC C.2). Both routes stop there with
  the same message and the same session state (`G7-evidence/after/division.log`). Older than this
  work; a task if the script is meant to work. Running it showed one more case of D-23: script
  mode prints Fellowship's echo of a declaration (`'Int' : 'type'  declared.`), which the kernel
  backend's text does not have (added to `DIVERGENCES.org`, D-23).
- **The ten failing tests**, the same IDs on every backend and on a clean `main` before this
  work (`tasks.org`, notes of `dbecdf6`). One cause for all ten: each compares a whole term with
  a pinned text that has the negation wrapper, `nc||μ'H1:~C.<H1||x*_F_>` (named `H1` or `b7`),
  where the term produced today applies the negation directly, `nc||x*_F_`
  (`G7-evidence/after/ten-failures-vv.log`). Either the pins or the unfolding is to be brought
  back in line; a decision about the calculus's terms, not about the kernel.
  - `tests/minicourse/test_evaluation_course.py`: `TestLesson10Strict::test_substitution_renames_every_binder`,
    `TestLesson10Strict::test_two_decisions_in_the_debate_about_c`, `TestLesson11Sigma::test_the_labelled_term`,
    `TestLesson8aUnfold::test_an_axiom_is_exposed`, `TestLesson8aUnfold::test_trace_and_term`,
    `TestLesson9Input::test_unfolded_term`
  - `tests/minicourse/test_sharing_course.py::TestLesson17Instances::test_the_debate_names_three`
  - `tests/test_unfold_exposure.py`: `TestALemmaIsExposed::test_bound_where_it_stands_the_lemma_is_captured`,
    `TestALemmaIsExposed::test_the_lemma_is_a_stack_element_of_its_statement`,
    `TestAnAxiomIsExposed::test_the_debate_about_the_axiom_stands_where_the_axiom_stood`
- **`aida-certificate-checking-architecture`** is still BACKLOG, although PLAN §11 had M5 close
  it. The direct type check (M5, the default since the cut-over) checks a term in one call with
  no intermediate snapshot; whether it also meets the task's "no rechecking of unchanged
  composition prefixes" I have not measured. Close it, or keep that part?
- **Plan item 31 (d)**: the eight tests that fail with eight workers and pass with ten are noted,
  not decided.

## 11. Proposals (PLAN §11)

Tasks proposed as obsolete or to be rewritten at M9. I changed none of their states.

| Task | Proposal |
|---|---|
| `aida-pexpect-read-window` | Fellowship route only now; lower to Q4 or cancel. |
| `aida-typecheck-parse-back-cost` | obsolete on the default route (the direct check parses nothing back; the kernel's reader replaces Lark); keep only if the replay route's cost matters. |
| `aida-negation-spelling-in-unfolding` | the kernel reads `~A` as `A -> false` in certificates (decision 9), so the direct check should accept both spellings; re-test on the default route, then close or rewrite for the replay route. |
| `aida-logic-in-machine-payload` | rewrite: the wrapper can read the logic from the kernel's environment (`env.logic`, `env.minimal`) instead of a payload field. |
| `aida-declaration-name-leak` | re-test on the kernel backend (the environment is immutable; the name table is the wrapper's). |
| `aida-fellowship-focus-firstorder-crash` | Fellowship route only: the kernel's engine refuses `focus` with a message (D-10). Lower or cancel. |
| `aida-fellowship-higher-order-instantiation` | decided by D-20 for the kernel (refused with a message); Fellowship route only. Cancel. |
| `aida-fsp-reserved-word-messages` | rewrite for the kernel's reader, or cancel. |
| `aida-superdeduction`, `aida-tactic-registration` | unaffected (PLAN §11). |

PhD-wide: a task in the supervision repository for the outcome "AIDA's kernel replaced and
audited", linked by reciprocal `SYNC_WITH`; not written by me.

## 12. Not done, and limits

- M9 stays DOING; `tasks.org` records the cut-over's evidence and what remains.
- The minicourses still describe Fellowship's role (the list above).
- The two routes are compared by the suite and the scripts, not on every possible document; the
  divergences above are where they are known to differ.
