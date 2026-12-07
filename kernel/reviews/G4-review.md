# Review of gate G4 (M5: the Python module, the parser switch, the direct type check)

AI-written (Claude Fable 5.2, the reviewing session), 2026-12-07. Packet: `G4-packet.md` at
`b869e6e`; range reviewed `d5235dc..b869e6e`. My scripts and logs are in `G4-review-checks/`
(its `README.md` says what each file is). Everything was run on the Mac Mini, on a
`git archive` of `b869e6e` with the module built from it and the Mac Mini's pinned Fellowship
(`d34ee5bd…`).

Words used here: the *replay* is today's type check (the term is turned into Fellowship's
steps, replayed, and the rebuilt term compared with the one sent); the *direct route* is
M5's (the kernel checks the term itself); a *shadow run* does both and compares; a *changed
term* is a term both routes accept, altered by me in one place so that it is usually wrong.

## Verdict: PASS WITH CONDITIONS

M5 built what the plan asks for. The benchmark table reproduces on an idle Mac Mini. The
module releases the interpreter while it works, a panic in it becomes a Python exception, and
the 95 reviewer certificates give the same report through it as through the command-line
tool. `aida-kernel`, the checker, is unchanged since `3977ecb` (empty diff).

I found four faults the packet's evidence could not show, because the suite contains almost
no wrong term (4 refusals among 7,838 type checks, 33 refused texts among 548,069) and the
sweep of the two routes left out the scripts in `lj`:

1. The direct route never compares the proposition written on a site with the one the kernel
   finds there. A term whose obligation or delegation carries the wrong proposition is
   accepted on the direct route and refused by the replay (2.1).
2. The direct route cannot read a document that declares a symbol whose sort takes a
   function (`lib/fol.fspy`): it writes the sort in a spelling Fellowship's language does
   not have, so every statement of such a document fails there (2.2).
3. The kernel's reader of the wrapper's grammar refuses two kinds of proof-term text that
   Lark reads, and reads a few differently (2.3).
4. A text with several million subtractions or arguments in a row and no bracket ends the
   interpreter (2.4).

None of them touches the default routes (`replay`, `lark`), and in no case did the kernel
accept a term that Fellowship itself refuses. Conditions 2 to 5 mend them; condition 6 makes
wrong terms part of the evidence of every later shadow run, since M6 and M7 rest on shadow
runs.

What I did not do: I did not run the triple check again (I compared its results file with
G3's), nor the profile of the IRIS documents, nor the five timed runs of the suite. I did
not run the mutation tool: `aida-kernel` did not change, and the tool is gone from the Mac
Mini (section 3).

## 1. What I did

| Duty (PLAN §9, G4; G3 review section 7) | Done | Result |
|---|---|---|
| Reproduce the benchmark table | `m5_bench.py --runs 5`, nothing else running (load average about 2) | reproduced: the 44,969-node term 0.593 s direct (0.588–0.596; the kernel's call 0.019 s) against 72.8 s by replay (72.7–73.6); 14.8 → 13.2 µs per node for k = 4 … 9; the benchmark certificate 0.030 s through the module, 0.029 s by the tool; 3,200 declarations 0.0024 s. The packet's load did not distort its numbers |
| The module: holding the interpreter | read `aida-kernel-py/src/lib.rs`; `module_checks.py` | released: another Python thread ticked 196 times (of at most 272) during five checks; 64 threads with 50 calls each get the answers of a serial run |
| The module: a panic | a scratch build with three functions that go wrong on purpose (`panic_patch.py`, `panic_run.log`) | a panic outside and one inside the interpreter's lock both give `RuntimeError`, and the module works afterwards. A stack overflow ends the process (signal 10), as it must: see 2.4 for where one can be provoked |
| The module: deep terms | `module_checks.py`, 87 cases, each in a process of its own | chains of λ, cuts, `t*e`, brackets, negations, nested witnesses, a quantifier over a body of 99,000 arrows, 5,000,000 declarations: checked or refused with a message (82 cases). Five cases, all of one kind of text, end the interpreter (2.4) |
| The shadow comparator's blind spots | read `_parse_shadow`, `kernel_tree.shape`, `_typecheck_shadow`, `_reason`, the fixture in `tests/conftest.py`; `shape_blind.py`; `wrong_modules.py` | 2.5 |
| The direct route's refusals against the replay's | the 30 statements of the stage-2 evidence no longer exist (2.6); instead `route_mutants.py`: 81,858 changed terms from 2,301 statements of all 335 scripts | 2.1, 2.2, 2.6 |
| The kernel's reader against Lark | `parser_fuzz.py`: 4,959,605 generated texts, 4,515,834 random strings, 688,625 short token sequences | 2.3 |
| The suite, slow tests included, on three settings | my copy, eight workers | defaults and both-on-shadow fail the same tests and write no mismatch (508,810 texts and 7,135 type checks compared); the kernel's routes fail those and the two tests the packet names (2.7) |
| The 95 reviewer certificates through the module | `tests/test_kernel_binding.py` in those runs | pass |
| G3 condition 2 on seeds the implementer did not use | `generator_vs_mutants.py`, seeds 910,000–912,999 | the unchanged checker 0 disagreements; `lj-keeps-conclusions-in-t*e` 21, `mutilde-term-keeps-conclusions-lj` 7, `instance-drops-the-other-names` 400, `subst-variant-ignores-the-body` 24 (all four 0 at G3) |
| G3 condition 3 | the two results files compared row by row; the diff of `triple_check.py` read | all 18,055 rows equal but for the folder name inside four messages |
| No test weakened | diff of `tests/`, `kernel/tests/`, `kernel/corpus/` over the range | one new fixture in `tests/conftest.py` and one new test file; nothing else |

## 2. Findings

### 2.1 The direct route does not look at a site's proposition

`route_mutants.py` unfolds every statement of every tracked script as the implementer's sweep
does (with the referent environment, which the sweep left out), takes each term both routes
accept and changes it in one place: a variable, a binder's name or proposition, a site's
proposition or kind, a dropped binder, a subterm put in another's place, a first-order term,
sort or variable. Each changed term goes through both routes.

| | changed terms |
|---|---|
| accepted by both | 22,032 |
| refused by both | 52,757 |
| replay refuses, kernel accepts | 6,662 |
| replay accepts, kernel refuses | 407 |
| all (2,301 statements, 328 scripts with a statement) | 81,858 |

The 6,662: in every one Fellowship accepted the steps, and the replay refused because the
rebuilt term differs from the one sent. To see why, I ran the comparison again on 244 scripts
(46,008 changed terms) with one more check of my own: the sites the kernel reports against
the sites of the term, in order, by kind, side and proposition. Of the 4,150 terms of that
run which the replay refuses and the kernel accepts, 3,054 have a site without a proposition,
1,095 have a site with another proposition than the kernel finds there, and one is a fault
of the replay (below). All 13,046 changed terms accepted by both, and all 1,616 unchanged
terms, pass my check.

So the whole difference is one thing. `core/ac/kernel_syntax.kernel_text` leaves the
propositions of sites out (the kernel's text has no place for them), the kernel reports each
site with its sequent, and `_typecheck_direct` throws that report away. The replay did
compare them, through the rebuilt term. A wrong proposition on a site is exactly what a fault
in unfolding would produce, and the rest of the wrapper reads a site's proposition from the
term. Condition 2.

The one fault of the replay: in `tests/discourse/beat_lattice.fspy`, renaming an unused
binder to the name of a binder in another branch makes the rebuilt term carry the wrong
proposition on a site (the wrapper looks the proposition up by name; `beat_case.log`). The
term is well typed and Fellowship accepts its steps; the kernel is right.

The 407 the other way: 359 are a wrong proposition on the wrapper `μx:P.<t||x>` at the root
of the term, which the replay peels off without looking and the kernel compares; 48 are a
wrong proposition on a variable, which the wrapper turns into the formula of a command that
the kernel then refuses. In all 407 the term is wrong and the kernel says so.

### 2.2 The direct route does not read a document whose symbols take functions

`lib/fol.fspy` declares `forallf, existsf : [termf -> form] -> form`. The direct route's
certificate takes its declarations from `wrap/debate_session.declaration_command`, which
writes the sort as the wrapper prints it, `(termf->form)->form`. Fellowship's language groups
sorts with brackets only: Fellowship answers `Parse error` to that line (`sort-paren.fsp`),
and the kernel's reader, rightly, refuses it too. So every statement of the document is
"not read" on the direct route: of its unchanged statements, one is accepted by the replay
and refused on the direct route (`one-fol.log`). The implementer's sweep did not see it
because `lib/fol.fspy` is in `lj` and the sweep skips `lj` scripts; the suite has no type
check in such a document. Condition 3.

The same function writes the declarations for the second Fellowship process of a registered
debate, on `main` too. I did not test whether a registered debate in such a document fails
there today; section 3.

### 2.3 The kernel's reader of the wrapper's grammar is not Lark's on three kinds of text

`parser_fuzz.py` compares the two readers as the shadow mode does, on generated texts: random
derivations of the grammar, printed with random extra brackets and spacing, with up to three
tokens dropped, doubled, swapped or replaced; and random strings of the characters the
lexers treat specially.

| Start symbol | read alike | refused by both | one reads, the other refuses |
|---|---|---|---|
| proposition | 346,610 | 643,895 | 0 |
| sort | 310,921 | 681,190 | 0 |
| first-order term | 346,976 | 645,105 | 0 |
| proof | 218,269 (*) | 771,296 | 3,518 |
| refutation | 229,576 (*) | 761,335 | 914 |
| random strings, all five | 186,024 | 4,329,810 | 0 |
| every sequence of up to four tokens, all five | 4,090 | 684,535 | 0 |

(*) including at least 15 texts that both read, to different trees. Propositions, sorts,
first-order terms and the lexis agree throughout. The differences, all in proof terms
(`parser-differences.jsonl` has the shortest of each kind):

- **A first-order application that begins with a bracket**, as the left side of `*`:
  `[x]x*k`. Lark reads it (the grammar's `fo_app`); the kernel's reader says "expected a
  proof term" (`tight_inner` has no case for `[`).
- **A destructor as the left side of `*` in a proof**: `(x:M).k*x`. For Lark this is `e*t`
  with `e` the destructor `(x:M).k`, the only reading there is. The kernel's reader gives
  the destructor all of `k*x` and then finds no proof; it tries the other split only under
  a λ (`destruct_split`).
- **Where several λ and destructors with `*` follow each other**, the two choose different
  splits: `\y:IN.(x:N)._T_*\y:P x-A.(x:N).1.2:R x?y!*y` (15 texts kept).

The wrapper's own printers write none of these (548,069 texts of the suite agree), so
nothing is wrong today. A person can write them, and `ACDC_PARSER=kernel` is to become the
default. Condition 4.

### 2.4 Text without brackets can be nested deeper than the readers' limit

Both readers refuse text nested deeper than 100,000 levels. They count brackets, binders and
right-nested operators. A chain that nests to the left is built in a loop and not counted:
`A - A - A …`, and the arguments of one application, `P a a a …`, `f a a a …`. The tree is as
deep as the chain is long, and what walks it afterwards recurses once per level.

| Text | Through | Result |
|---|---|---|
| statement of 1,000,000 subtractions | `check_direct` | accepted, 0.44 s |
| statement of 5,000,000 subtractions (20 MB) | `check_direct` | the interpreter ends (signal 10) |
| 5,000,000 subtractions, 5,000,000 arguments | `parse_wrapper_tree` | read |
| 20,000,000 subtractions or arguments (80 MB, 40 MB) | `parse_wrapper_tree` | the interpreter ends |

No document comes near such a size, and through the wrapper Python gives up long before
(Lark, then `str`). But the module is to be called on certificates from outside (the audit's
queue), plan item 23 asks that no input ends the interpreter, and the limit's own message
promises it. Condition 5.

Beside it, in `growth_args.log`: the time of a check grows with the square of the number of
arguments of one predicate (1,000 arguments 0.012 s, 4,000 0.18 s, 16,000 3.0 s; functions
and chains of subtractions grow linearly). Nothing real has more than a handful of
arguments; it shows that some step walks the whole application once per argument. To be
found, not a condition.

### 2.5 What a shadow run can and cannot notice

*The comparison itself is sound.* A planted difference is recorded, kept for the test and
written to the log (`shape_blind.log`). `shape` compares every field of every node; lists
against tuples and text against subclasses of text would escape it, and I found the two
readers' trees equal in exact types too. Three things about the bookkeeping:

- The count "both read" is taken before the trees are compared, so the statistics cannot
  show a tree that differs. "548,036 read by both alike" rests on no test having failed and
  on the log file not existing; the packet should say that the file is absent.
- The fixture clears the list at the start of each test. A difference recorded outside a
  test's body (collection, a fixture of wider scope, a child process) fails no test; only
  the log file has it.
- For two refusals the codes are compared wherever Fellowship's message has one. On my
  changed terms that would report 6,045 of the 52,757 terms both routes refuse (2.6). The
  suite has four such terms, all with the same code, so this has not shown yet. It will in
  M6 and M7.

*What it cannot notice is a kernel that accepts too much*, because the suite hardly offers
it a wrong term. `wrong_modules.py` builds the module from a checker with one deliberate
fault and runs (a) the whole suite with both switches on shadow, (b) my changed terms on
every fourth script:

| Checker | (a) suite on shadow: mismatches | reviewer's certificates that fail through the module, in the same run | (b) of 20,873 changed terms: the replay refuses, the kernel accepts, and it is not a site's proposition |
|---|---|---|---|
| unchanged | 0 | 0 | 3 |
| a variable's proposition is not compared | 4 | 17 | 1,672 |
| a binder's proposition is not compared | 0 | 3 | 2,256 |
| the name of a λ may be taken already | 0 | 3 | 8 |
| `lj` keeps the conclusions in `t*e` | 0 | 1 | 3 |

(The unchanged checker's 3 are terms of 2.1 whose message my count could not read to its
end; a number above 3 is a detection.) The shadow run of the suite noticed one wrong checker
of four, through its four refused terms. The changed terms noticed three. The `lj` fault was
noticed by neither: there are 55 changed terms in `lj` in all, because a debate's unfolded
term seldom type-checks in `lj`. All four were noticed by the reviewer's certificates, which
`tests/test_kernel_binding.py` sends through the module and compares with the command-line
tool; that test is not part of the comparison of the two routes, and under the kernel backend
of M7 the tool and the module will be the same checker.

PLAN §9 expects at G6 that three wrong kernels, this `lj` fault among them, are "caught by
shadow runs". As the suite stands they would not be.

Condition 6.

### 2.6 The statements both routes refuse

The gate asks about the 30 statements both checks refused in the stage-2 evidence of
`aida-shared-subarguments` (October, 47 scripts). Those refusals are gone from today's
scripts. Of the 58 statements both routes refuse in the packet's sweep, three have a cause
of their own (`eval/tweety/spelling_one_argument.fspy`, `Hyp_ccl_match` on both routes). The
other 55 come from the sweep passing no referent environment: with it, as the service passes
it, 34 are accepted by both routes, and 21 are not statements but the graph's nodes for a
referent's witness ("a witness for ?c of he_whistles"). The packet's note on these (section
6a) is half right.

The changed terms give the comparison the gate wanted. Of the 52,757 both routes refuse:

| | terms |
|---|---|
| the replay refuses because the rebuilt term differs (no code of Fellowship's) | 9,749 |
| the same code on both routes | 36,963 |
| different codes | 6,045 |

The different codes are of a few kinds, each explained by the order in which the two look:
the kernel compares a binder's proposition (`AnnotationMismatch`) or the shape of the
statement (`ConstructorMismatch`) before it reaches the leaf or the name Fellowship stops at
(`Not_trivial`, `Name_clash`, `Hyp_ccl_match`, `Undefined`, `No_elim`, `Need_args`,
`Elim_coward`). `mutants-summary.log` has the table of pairs.

Coverage by logic is thin: 55 changed terms in `lj`, 7 in minimal logic, the rest in `lk`.
Most unfolded statements of the `lj` scripts are refused by both routes unchanged. The
kernel's `lj` rules were tested at M3 and M4 on certificates; what is thinly tested is the
direct route writing an `lj` document.

### 2.7 The suite on the three settings

In my copy, with the slow tests and eight workers: defaults 18 failed, 5,546 passed; both on
shadow the same 18, no mismatch file; the kernel's routes those 18 and
`test_site_names.py::TestGrammar::test_no_other_name` and
`test_pipeline_logging.py::…::test_every_phase_hands_over_its_artifact`, as the packet says.
With ten workers (`-n auto`, as the packet ran it) the defaults fail the 10 tests known since
G0. With eight workers eight more fail, on every setting alike (six of
`test_superdeduction_course.py`, two of `test_recorder.py`): they depend on which tests
share a worker. That is older than M5.

### 2.8 Smaller points

- One call of the module costs about 20 µs for a short text (a thread with its own stack per
  call), against 360 µs for Lark; building the objects in Python adds 30 µs.
- A check cannot be interrupted from the keyboard while the kernel's thread runs. At 19 ms
  for 45,000 nodes this does not matter.
- `kernel_text` raises `Unprintable`, and other faults in writing the certificate raise
  their own exceptions; on the direct route they leave `typecheck` as they are, not as
  `TypeCheckFailed`, which is all the callers in `wrap/service.py` catch. None occurred in
  81,858 changed terms.
- `make install` now runs a release build of the kernel where cargo exists; on the MacBook
  that is a heavy step.

## 3. For the author

New:

1. **A site without a proposition.** The replay refuses a term in which a site has none; the
   kernel has no objection. On the direct route, refuse it as the replay does, or accept it?
   I recommend refusing: unfolding always writes the proposition, and the rest of the
   wrapper reads it.
2. **`declaration_command` and sorts that take a function** (2.2). On `main` the same
   function writes the declarations for the second Fellowship process of a registered debate.
   If you want it looked at there, it needs a task in `tasks.org`; I have not tested it and
   have not added one.
3. **Eight tests depend on the number of workers** (2.7): with eight workers they fail on
   every setting, with ten they pass. Older than M5; a task in `tasks.org` if you want it
   followed.
4. **The mutation tool on the Mac Mini** was a temporary copy and went with a restart.
   Installing it again (`cargo install cargo-mutants`, into `~/.cargo/bin`) is yours to
   allow; it is needed the next time `aida-kernel` changes, which condition 5 may cause.

Still open from G3 (none blocks M6): plan items 21, 22, 24, 25, and `kernel/HANDOFF.md`.

## 4. The G3 conditions

| Condition | State |
|---|---|
| 1. My files unchanged | done, `d5235dc` (no later change to any of them) |
| 2. Generator | done; the same on 3,000 seeds of my choosing (section 1) |
| 3. Triple check | done; the Mac Mini's results equal the MacBook's row by row |
| 4. `tasks.org` | done |

Review section 7 of G3: the 95 certificates through the module, done; the mutation table,
not needed (the checker is unchanged); the author's decisions, none taken yet.

## 5. Conditions

Before M6's own work, with the evidence in a short note `kernel/reviews/G4-conditions.md`
(I read it before M6 goes on):

1. **My files.** Commit unchanged: this review, `G4-review-checks/` (the logs too), plan
   items 28 to 30.
2. **Sites on the direct route.** `_typecheck_direct` compares the sites the kernel reports
   with the sites of the term, in order: kind, side and proposition (as the replay compares
   propositions: up to bound names and the spelling of `~` and `-`), and refuses on a
   difference. A site without a proposition is refused until the author decides otherwise
   (section 3, point 1). Evidence: `route_mutants.py` on all scripts gives no changed term
   that the replay refuses and the direct route accepts, other than those where Fellowship
   accepted the steps and the sites agree (today: one, 2.1).
3. **Sorts in the certificate.** The direct route writes a sort as Fellowship's language
   reads it. Evidence: the sweep of the two routes without the exclusion of `lj`, with the
   referent environment passed as `wrap/service.py` passes it, and with the graph's witness
   nodes left out: no statement accepted by one route only.
4. **The reader of the wrapper's grammar.** It reads the three kinds of text of 2.3 as Lark
   does. Evidence: `parser_fuzz.py --source grammar` for 480 seconds and `--source short
   --length 4` with no difference; the texts of `parser-differences.jsonl` in the reader's
   tests.
5. **Depth.** Both readers refuse a text whose tree would be deeper than their limit, the
   chains built in loops included (or what walks the trees no longer recurses per level).
   Evidence: the cases of `module_checks.py` with no process ended by a signal. If
   `aida-kernel` has to change for it, the mutation table again.
6. **Wrong terms in every shadow run.** `route_mutants.py` (take it into `kernel/tools/` and
   change it as needed; it is the reviewer's until then) is run with every shadow run that a
   packet reports, on all scripts, and its table is in the packet. It also changes the
   arguments' own proof terms of the scripts in `lj` and in minimal logic, which type-check
   there where unfolded debates seldom do, so that each of the two has at least 1,000 changed
   terms; evidence: the wrong checker `lj-keeps-conclusions-in-t*e` gives a term the replay
   refuses and the kernel accepts. The comparator counts a
   tree that differs apart from "both read"; the packet states that the mismatch log does
   not exist after the run. For two refusals, either only acceptance is compared and the
   pairs of codes are tabulated, or the pairs that count as the same refusal are listed in
   `core/ac/fellowship_codes.py`; no silent widening.
7. **`tasks.org`**: M5 is `DONE` when conditions 1 to 6 are done, with this review and the
   note as the gate's record.

## 6. The packet's deviations

- A second reader in `aida-elab` for the wrapper's grammar: agreed. The wrapper's language
  is not Fellowship's, and the trees must come back exactly. It makes condition 4 necessary.
- The spelling fallback that does not exist: agreed, nothing to switch off.
- The signature built on every call: agreed for M5 (plan item 23); 0.0024 s for 3,200
  declarations.
- The session parameter of the service left to M7: agreed.
- Two tests fail on the kernel's routes: agreed for M5. Both must be settled by M9, when
  those routes become the default: the first by a message the test accepts from either
  reader, the second by deciding what the direct route hands over in place of "what
  Fellowship rebuilt".

## 7. What the G5 packet must contain

Besides what PLAN §9 asks for M6 and M7:

- the note of section 5 and where each condition was done;
- for every shadow run reported: the table of `route_mutants.py` on all scripts under the
  same settings, the logics of its terms counted, and the statement that no mismatch log
  exists; for M7 also a comparison of step sequences that go wrong, not only of those the
  suite sends;
- the sweep of the two routes with the `lj` scripts;
- the cases of `module_checks.py` and the 95 certificates through the module again, since
  M6 moves the environment into the kernel;
- the author's decisions on section 3 here and of G3 that have been taken.
