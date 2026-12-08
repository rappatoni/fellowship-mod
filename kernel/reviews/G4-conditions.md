# G4 conditions, and the author's decisions of plan item 32 (a, c)

AI-written by the implementing model (Claude Opus 5.5), 2026-12-08, as G4 review section 5
asks: the evidence for each condition, read by the reviewer before M6 goes on. It also reports
plan item 32 (a) and (c), done before M6's own work as the item asks, and the stale
`aida-kernel` found on the Mac Mini. Evidence: `kernel/reviews/G4-conditions/` (its `README.md`
says what each file is). Everything was run on the Mac Mini on clean builds (section 3), with its
pinned Fellowship (`d34ee5bd…`).

Commits: `296197c` (condition 1), `f560571` and `053cb25` (plan items 31 and 32, the
reviewer's text), `39f9235` (conditions 2 to 6), `ad9e608` (plan item 32 a and c), and the commit of
this note (condition 7, the evidence).

## 1. Summary

- All seven conditions are met. The direct route now compares the sites, writes sorts as
  Fellowship reads them, its reader reads as Lark does on the reviewer's texts and on 480 s
  of generated ones, no input of the module ends the interpreter, and every shadow run below
  comes with the comparison of the two routes on wrong terms.
- On 102,597 changed terms from all scripts, the replay refuses and the kernel accepts 7, all
  of the kind condition 2 allows (Fellowship accepted the steps, the sites agree; the replay's
  rebuilt term is wrong). The wrong checker `lj-keeps-conclusions-in-t*e` is noticed (2 terms
  that the replay and the correct kernel refuse and it accepts).
- The Mac Mini's release `aida-kernel` was stale from G2 condition 4 until this session.
  Rerun with a clean build, every piece of evidence that used it gives the same result
  (section 3). Builds are now keyed to the sources' contents.
- Plan item 32 (a) and (c): D-20 and D-21 are in SPEC, DIVERGENCES and the checker; 5
  certificates of the full corpus change (2 of the committed corpus), each a listed divergence;
  the mutation table has no survivor (133 caught, 0 missed), four hand-made wrong checkers of the
  new conditions are caught, the generator on 3,000 seeds agrees with Fellowship, and the 98
  reviewer certificates give the same report through the module and the tool.
- The `declaration_command` fault of review 2.2 is live on `main` (a registered debate in an
  `lk` document with a sort that takes a function is refused); mended on `kernel-rewrite`; task
  `aida-declaration-sort-brackets` in `tasks.org`.

## 2. The conditions

| Condition | Where | Evidence (`G4-conditions/`) | Result |
|---|---|---|---|
| 1. The reviewer's files | `296197c` | — | the review, its 41 check files (logs and other files `.gitignore` holds back force-added), plan items 28–30; items 31 and 32 likewise (`f560571`, `053cb25`) |
| 2. Sites on the direct route | `39f9235`: `core/dc/typecheck.site_difference` | `rm-all.summary.txt`, `rm-all.jsonl.gz` | below |
| 3. Sorts in the certificate | `39f9235`: `core/ac/prop_render.sort_to_command`, `wrap/debate_session.declaration_command` | `typecheck-sweep.jsonl.gz`, `S-typecheck-sweep.log`, `registered_fol.py`, `registered-debate-main.log` | below |
| 4. The wrapper reader | `39f9235`: `aida-elab/src/wrapper.rs` | `parser-grammar.log`, `parser-short.log`, `tests/kernel_reader/` | below |
| 5. Depth | `39f9235`: `wrapper.rs`, `parser.rs` | `module_checks.log` | below |
| 6. Wrong terms in every shadow run | `39f9235`: `kernel/tools/route_mutants.py`, `wrong_module.py`, `core/ac/syntax.py`, `core/dc/typecheck.py` | `rm-all.*`, `rm-wrong-lj.*`, `shadow-stats.jsonl`, `failed-shadow.txt` | below |
| 7. `tasks.org` | this commit | — | M5 `DONE`, with the G4 review and this note as the gate's record |

### 2.1 Condition 2: the direct route compares the sites

`_typecheck_direct` compares the sites the kernel reports with the term's own, in printing
order, by kind, side and proposition (`canonical_prop`: up to bound names and the spelling of
`~` and `-`, as the replay compares propositions), and refuses on a difference ("sites" among
the codes). A site without a proposition is refused, as the author decided (plan item 31 a).
A fault while writing the certificate is now `TypeCheckFailed` (review 2.8). Tests:
`tests/test_kernel_binding.py::TestTheDirectRouteComparesSites`.

`route_mutants.py` on all 335 scripts (328 with a statement; condition 6 below for what it
changes): 102,597 changed terms, 4,567 unchanged terms (4,495 accepted by both routes, none by
one only).

| | changed terms |
|---|---|
| accepted by both | 24,819 |
| refused by both | 74,524 |
| replay refuses, kernel accepts | 7 |
| replay accepts, kernel refuses | 3,247 |

The 7: in every one Fellowship accepted the steps (the replay's reason is "shape", the rebuilt
term differs) and the kernel's sites agree with the term. Five are a binder renamed to the name
of a binder in another branch, after which the replay's rebuilt term carries a wrong
proposition on a site (`legal_priorities.fspy`, `DungTheoryPlotterExample_af.fspy`,
`RankingSemanticsExample_example4b.fspy`, `ex4.fspy`, `turkey_action.fspy`): the kind of the
review's `beat_lattice` case, where the wrapper looks a site's proposition up by binder name.
Two are a leaf renamed in an `lj` argument (`t_dne.fspy`, `seq_mcs_closed.fspy`, argument
`nofalse`), where the rebuilt term differs at the leaf's name. The review counted one such term
among 81,858; this run changes more terms, `lj` ones among them.

The 3,247 the other way are all a changed annotation: a binder's proposition (2,331, refused
`AnnotationMismatch`) or a leaf's (916: `Not_trivial` 687, `Undefined` 203,
`ConstructorMismatch` 26). The replay does not compare annotations it rebuilds itself; on the
direct route a leaf's proposition becomes a command's formula. In every one the term is wrong.

### 2.2 Condition 3: sorts as Fellowship reads them

`declaration_command` writes a sort grouped with brackets (`[termf -> form] -> form`), and the
direct route's certificate takes its declarations from it, as does a registered debate's second
session (plan item 31 b). Tests: `test_a_sort_taking_a_function_is_written_with_brackets`
(the direct route and a registered debate in such a document).

*On `main`* (`5740a8a`, run read-only in the main worktree, `registered_fol.py`): an `lk`
document declaring `forallf : [termf -> form] -> form` and registering a debate whose term
mentions it is refused at `cedat tempus.`: "debate 'r': `declare forallf :
(termf->form)->form.` refused in its session: … Parse error". The same document with
`forallf : termf -> form` registers. So the fault is live on `main`; nothing there was changed
(task `aida-declaration-sort-brackets`). `lib/fol.fspy` itself cannot reach it: it is in `lj`
and minimal logic, where debates are refused before any session starts.

The sweep (`kernel/tools/typecheck_sweep.py`) now takes every logic, passes the referent
environment as `wrap/service.py` does, and leaves out the graph's witness nodes
(`debate_graph.witness_key`). On the 335 tracked scripts (326 with a statement; 7 without one,
2 over the time limit of 300 s): 4,183 statements (`lk` 4,155, `lj` 14, `lj` minimal 13, `lk`
minimal 1), 4,156 accepted by both routes, 27 refused by both, **none accepted by one route
only**. The 27 are `Hyp_ccl_match` on both routes: 24 unfolded debates in `lj` and minimal logic
(`lib/fol.fspy` 9, `even_loop.fspy` 8, `self_attack.fspy` 4, `fo_forall.fspy` 2,
`fo_exists_forall.fspy` 1), whose leaves name a conclusion `lj` drops, and the 3 statements of
`eval/tweety/spelling_one_argument.fspy` the review found with a cause of their own. (A first
run of the sweep tested witness nodes by the wrong key, `w#`, which marks a referent's context
entry: it kept the witness nodes and left out 43 statements in a referent context. The run
above is the corrected one; the first is not reported.)

### 2.3 Condition 4: the wrapper reader reads as Lark does

The three kinds of text of review 2.3:

- a first-order application beginning with `[` before `*` (`[x]x*k`): read as `fo_app`;
- a destructor before `*` in a proof slot (`(x:M).k*x`): the destructor's `*`-chain, first read
  as long as it can be, is split again;
- several λs and destructors with `*`: the chain is laid out flat with the binders opened
  before each part, and split after the last part that lets both sides read, the left operand
  as long as possible, the proof on the right read again the same way.

Lark's grammar is ambiguous on the last two, and Lark 1.3.1 resolves an Earley forest by the
order in which derivations were made (`StableSymbolNode`, ordered sets), not by a stated rule;
its choice does not depend on the hash seed (seeds 0–7 give the same trees). The rule above is
the one its choices follow on every text the fuzzer produced.

`parser_fuzz.py` (the reviewer's, unchanged) on the clean build: `--source grammar --seconds
480`: 2,078,192 texts read alike, 4,996,216 refused by both, 0 differences; `--source short
--length 4`: 4,090 read alike, 684,535 refused by both, 0 differences. The 96 texts of
`parser-differences.jsonl` are in `tests/kernel_reader/` and read alike by both readers
(`test_the_reviewers_texts_are_read_as_lark_reads_them`).

### 2.4 Condition 5: depth

Both readers (the wrapper's grammar, `wrapper.rs`; Fellowship's language, `parser.rs`) count
the left chains built in loops: subtractions, conjunctions and disjunctions (Fellowship's
language), arguments of a predicate, applications of a first-order term. Each `nested` call
records the deepest level reached; a chain is refused once its length and the deepest level of
its elements pass the limit, so no tree is deeper than 100,000 levels. Backtracking restores the
recorded level with the position. `aida-kernel` is unchanged by this condition.

`module_checks.py` (the reviewer's, unchanged): 87 cases, each in a process of its own, 0 ended
by a signal. The five that ended the interpreter at G4 are refused with "text nested less
deeply": 20,000,000 subtractions or arguments through `parse_wrapper_tree`, 5,000,000
subtractions through `check_direct` (and 50,000,000 of each). Tests:
`test_a_left_chain_deeper_than_the_limit_is_refused` (four shapes, one of them 30,000 brackets
around a chain), `test_a_statement_with_a_left_chain_deeper_than_the_limit_is_refused`.

### 2.5 Condition 6: wrong terms in every shadow run

`kernel/tools/route_mutants.py` is the reviewer's script, taken over: paths from the script's
place, a summary table (written beside its rows), and three changes.

1. *`lj` and minimal logic.* The scripts in those logics have five arguments in all, minimal
   logic none, so their arguments alone cannot give 1,000 changed terms. For them the script is
   run once more with every `theorem … qed.` as `argument … dixi.` (the same steps; the wrapper
   then records the terms), and each term is changed up to 2,000 times in rounds of the
   candidate changes, a changed term already made dropped. With `--lk-in-lj` every `lk` script
   is also run in `lj`: its arguments that Fellowship still accepts there, and both routes
   accept, are `lj` terms.
2. Arguments whose term cites another argument are left out (recorded as skipped): the
   certificate does not declare the cited argument, and the wrapper type-checks only unfolded
   terms, where citations are expanded.
3. The graph's witness nodes are left out, as in the sweep.

| logic | source | changed terms | both accept | both refuse | replay refuses, kernel accepts | replay accepts, kernel refuses |
|---|---|---|---|---|---|---|
| lj | argument | 536 | 70 | 437 | 0 | 29 |
| lj | argument (lk script run in lj) | 34,134 | 5,788 | 25,595 | 2 | 2,749 |
| lj | statement | 37 | 9 | 27 | 0 | 1 |
| lj minimal | argument | 1,668 | 166 | 1,459 | 0 | 43 |
| lj minimal | statement | 7 | 2 | 4 | 0 | 1 |
| lk | statement | 66,208 | 18,782 | 46,998 | 5 | 423 |
| lk minimal | statement | 7 | 2 | 4 | 0 | 1 |

`lj`: 34,707 changed terms; minimal logic: 1,682.

*The wrong checker.* `wrong_module.py` builds the module from `lj-keeps-conclusions-in-t*e`
(G3's `hand_mutants.py`) in a copy; `route_mutants.py --statements 0 --lk-in-lj` with it
(`rm-wrong-lj.*`): 37,932 changed `lj` terms, of which the replay refuses and the wrong kernel
accepts 3. The same three scripts with the same options through the correct module
(`rm-three-correct.jsonl`; `route_mutants.py` seeds its changes per script, and the 924 rows
come in the same sequence) show which of them the fault let through: on `aspic_random_04.fspy`
(argument `p0`) and `self_attack.fspy` (`SelfAttack`), both `swap-subterm`, the replay and the
correct kernel refuse with `Hyp_ccl_match` and the wrong kernel accepts. The third
(`t_dne.fspy`, `nofalse`, `leaf-name`) is one of the seven of 2.1, accepted by the correct
kernel too. **The wrong checker is noticed by two terms.**

*The comparator.* The parser's shadow counts a tree that differs ("both read, trees differ")
apart from "both read alike". For two refusals the type check's shadow compares acceptance
only and counts the pair of codes (the statistics file tabulates them); the codes are not
compared, since the two check in different orders (review 2.6: 6,045 of 52,757 jointly refused
terms had different codes). `route_mutants.py` tabulates the pairs too (`rm-all.summary.txt`:
74,524 terms both refuse, 31 pairs).

*The shadow run that goes with this table* (the same commit, both switches on shadow, slow
tests included, `-n auto`): 5,660 passed, the 10 failures of the default settings
(`failed-shadow.txt`); 572,382 texts read alike, 0 read to different trees, 33 refused by both,
0 refused by one; 7,716 type checks accepted by both, 4 refused by both (`Not_trivial` on both),
0 accepted by one only. **The mismatch log does not exist after the run.**

## 3. The stale `aida-kernel` on the Mac Mini

*What happened.* The Mac Mini's copy of the worktree was kept up to date with `rsync -a`, which
keeps the MacBook's modification times. A source that changed after the Mac Mini's last build
could arrive looking older than that build, and cargo, which compares times, kept the old
binary. The release `aida-kernel` there (built 2026-12-07 09:19, SHA-256 `28c7e1d2…`) still had
the `alpha.rs` before G2 condition 4 (`e760847`): it took `forall p:bool, p` and
`forall q:bool, p` as equal up to bound names. Found when a release-mode run of
`kernel_rules.rs` failed where the debug run (what `make kernel-check` runs) passed, and
confirmed with a certificate whose annotation differs only in that way (the stale tool
accepted it, the module and a clean build refuse it with `AnnotationMismatch`). The module
`aida_kernel` was built by maturin separately and was right. G2's review found that the old
comparison let no wrong term through (annotations are compared, never used); nothing below
changed.

*What used the tool since G2 condition 4, and the reruns* (clean build of the same sources
plus the conditions' reader changes, `aida-kernel-clean-pre32`, SHA-256 `4dac114d…`):

| Evidence | Then | Rerun | Same? |
|---|---|---|---|
| `make kernel-check` on the Mac Mini (G3, G4 packets) | 703: 684 agree, 11 listed, 8 outside | clean `make kernel-check` (`kernel/target` moved aside first): 703: 684, 11, 8 | yes |
| full-corpus check (G3 packet: 18,048 agree, 11 listed, 8 outside) | stale tool | stale and clean tool on all 18,067 certificates: 0 with another report (`R1-stale-vs-clean-full.jsonl`) | yes |
| `G4-evidence/adversarial-terms.md` (the tool's column) | 95 the same as the module | clean tool: the same table, 95 of 95 (`R4-adversarial-terms.md`); stale and clean on all 98 certificates now in `terms/`: 0 with another report | yes |
| triple check on the Mac Mini (G3 condition 3, `G4-evidence/triple-mini`, tool `bc76dc3e…`) | 18,055 accepted certificates as on the MacBook | clean tool, `--jobs 8` (`R2-triple/`, `R2-triple.log`), run after the regeneration of section 4, so on 18,051 accepted certificates (the four D-20 ones are refusals now): row by row every field equal on all 18,051 but one label, Rocq's row of `8fbc73219d3c3823` naming the listed divergence D-21 instead of D-16 (its directive, section 4); closing 18,051 ok | yes |
| export trial on the Mac Mini | 179 of 200 | does not call `aida-kernel` (it exports through Fellowship to Rocq) | unaffected |
| M5 benchmark, the k = 9 certificate by the tool | 0.028 s | 5 runs: 28.0–30.0 ms, median 28.5 (`R6-timing.log`) | yes |
| G3 condition 2, `generator_vs_mutants.py` | built in its own copy, whose state I cannot tell now | the reviewer's run on a fresh archive (seeds 910,000–912,999) gave the same; the generator on the new kernel, below | — |

The shadow runs, the sweeps and `route_mutants.py` use the module only.

*What keeps it from happening again.* The Mac Mini's copy is now updated with `rsync -rlpc`
(contents compared; a copied file gets a fresh time). And `kernel/tools/source_stamp.py`, which
`make kernel` and `make kernel-check` run, keys each build to a hash of the kernel's sources: if
they differ from those of the last build of that artifact, the kernel's packages are cleaned
first (debug, release and maturin's folder). The reviewer's practice of building from a fresh
archive is the other safe way, and the mutation run below does so.

## 4. Plan item 32 (a) and (c)

*Changes* (`ad9e608`): `check.rs` (`quant`: after the quantifier of the right kind is recognised, its
sort's result `bool`, or `type`, is `Predicate_variable` of its first name, for all four rules);
`subst.rs` (the names a renamed binder avoids include the quantifier's own); the message of
`Predicate_variable`; SPEC (introduction, A.3, the four rules of A.4 and A.5, Part B's
quantifier steps, Part D); DIVERGENCES D-20 and D-21 (and notes in D-07, D-16); tests
(`kernel_rules.rs`: the four rules against quantifiers over `bool`, `N -> bool`, `type`; the
instance of the reviewer's example and of one whose body uses the other name); the three
certificates of `pending/` in `terms/` with their codes (`predicate-alias`, `bool-alias`:
`refused Predicate_variable`; `rename-own-unused-name`: `refused Not_trivial`); the directive of
`corpus-src/divergences/06-renamed-name-repeated.fsp` (D-21, goals differ from step 1; its
`term-site-prop` removed, since the kernel's goal there is now Fellowship's); the reviewer's
directive in `adversarial/steps/08-bool-quantifier.fsp` and line in `adversarial/README.md`,
unchanged. `aida-kernel`: 1,234 lines.

*Certificates whose verdict changes*, comparing the clean pre-change tool with the new one on
the certificates as they were (`changed-full.jsonl`, `changed-committed.jsonl`):

| Certificate | Corpus | Source | Before | After | Divergence |
|---|---|---|---|---|---|
| `dd8821da80f29251` | committed and full | `adversarial/steps/08-bool-quantifier.fsp` theorem `b1`, `lk` | accepted | refused `Predicate_variable` at 1 | D-20 |
| `02e2865058efa234` | full | the same, `lk` minimal | accepted | refused `Predicate_variable` at 1 | D-20 |
| `6437488fc7e75b85` | full | the same, `lj` | accepted | refused `Predicate_variable` at 1 | D-20 |
| `9bfa4e7a309db7ab` | full | the same, `lj` minimal | accepted | refused `Predicate_variable` at 1 | D-20 |
| `8fbc73219d3c3823` | committed and full | `corpus-src/divergences/06-renamed-name-repeated.fsp` antitheorem `u` | accepted, D-16 goals differ from step 2 | accepted; the kernel's goal at the site is now Fellowship's | D-21, goals differ from step 1 |

The certificates were regenerated from the recorded traces with the directives
(`trace_to_cert.py kernel/corpus-full`, then `curate_corpus.py kernel/corpus-full
kernel/corpus`; no replay, the traces are unchanged). In the committed corpus exactly the two
certificates above changed, and `index.jsonl` holds the same 703 entries in another order
(the curation orders by size). The three D-20 certificates of the full corpus are *logic
variants* of `b1` (`logic_variants.py`): their source is `variant:dd8821da80f29251#…`, not a
script, so `trace_to_cert.py` now lets a variant take its base attempt's directive **when it
is a refusal**, which the checker verifies on the variant's certificate. A "goals differ"
directive stays with the logic it was written for: it is a claim about the proof-state engine
(M7), and inheriting it would have marked seven variants of the reviewer's D-18 and D-19
scripts that nothing has checked yet (a first regeneration did, and was redone).

After regeneration, with the new tool (`B-kernel-check.log`, `B-corpus-full.out`):

| Corpus | certificates | agree | listed divergences | outside the fragment |
|---|---|---|---|---|
| committed (`make kernel-check`) | 703 | 683 | 12 (11 before) | 8 |
| full | 18,067 | 18,044 | 15 (11 before) | 8 |

`kernel_rules.rs` and the corpus test of `checker.rs` (its count of listed divergences, 11 → 12)
pass; `make kernel-check` passes.

*The rest of the evidence the item asks for:*

- *Mutation table* (`C-mutants.log`): `cargo mutants -p aida-kernel -j 4 --timeout 60`
  (27.1.0) on a fresh copy of the sources: 174 mutants, 133 caught, **0 missed**, 38 unviable,
  3 timeouts (`Sigma::reset`'s comparison twice, `fresh_variant`'s negation: loops without
  end, as at G3). The count is G3's: the new conditions sit in a `matches!` pattern and in a
  statement, which cargo-mutants does not change (its mutants of `quant`'s guard and body are
  caught). So four wrong checkers were made by hand (`hand32.py`, `C-hand32.log`), each run
  against `kernel_rules.rs` and `checker.rs`: without `type` in the test, caught by
  `no_quantifier_rule_for_propositions_predicates_or_sorts`; without `bool`, and without the
  refusal at all, caught by it and by the committed corpus and the reviewer's certificates;
  without the quantifier's own names among the taken ones, caught by
  `a_renamed_binder_avoids_the_names_of_its_quantifier`, the committed corpus and the
  reviewer's certificates.
- *Generator* (`D-generator.log`): `gen_fuzz.py` with the new tool, seeds 600,000–602,999:
  3,000 seeds, 0 disagreements with Fellowship, 0 generator faults.
- *The reviewer's certificates* (`E-adversarial-terms.md`, `E-binding.log`): all 98 now in
  `terms/` give the same report through `aida_kernel.check_certificate` as through
  `aida-kernel check`, each the expected verdict; `tests/test_kernel_binding.py` 213 passed.
- *The shadow run and the wrong terms under the new kernel* (`F-*`; the module rebuilt from
  `ad9e608`'s sources): `route_mutants.py --lk-in-lj` on all scripts, 103,016 changed terms (4,580
  unchanged, none accepted by one route only); the replay refuses and the kernel accepts the
  same 7 of 2.1, all with Fellowship accepting the steps and the sites agreeing; `lj` 34,705,
  minimal logic 1,682 (`F-rm-all.summary.txt`). The whole suite with both switches on shadow:
  5,663 passed, the same 10 failures (`F-failed-shadow.txt`); 571,303 texts read alike, 0 read
  to different trees, 33 refused by both, 0 by one; 7,708 type checks accepted by both, 4
  refused by both (`Not_trivial` on both), 0 accepted by one only. **The mismatch log does not
  exist after the run.**

(b) is confirmed, nothing to do. (d) is for M8. (e) `kernel/HANDOFF.md` is out of the worktree
(moved to the session's scratch folder, not committed). (f) the printer mode comes with M7.

## 5. Other things found

- `lib/division.fspy` does not load: Fellowship refuses its first line, `minimal. lk.` (Parse
  error at character 22). Older than this work; not changed.
- On the MacBook I ran `source_stamp.py check` once by mistake; it cleaned the MacBook's
  `kernel/target` build products of the kernel's packages. Nothing there used them (the module
  has never been installed on the MacBook).
