# Gate G1 — review packet (M1: the specification)

AI-written by Claude Opus 5.5 (the implementing model), 2026-12-06, for the review by Fable
that `kernel/PLAN.md` section 9 prescribes. Opus does not write or edit review files; the review
goes to `kernel/reviews/G1-review.md`.

## 1. Commit range

- Base: `f1b2ba1` (the G0 review and the plan amendments, committed unchanged as condition 5).
- M1: `a15f371` … this packet's commit, on `kernel-rewrite`. Nothing merged or pushed.
- `a15f371` is the reviewing session's notice (`G1-notice-fellowship-unsound.md`,
  `G1-notice-checks/`) and plan amendments 7 and 8, committed unchanged as the notice asked.

| Commit | What |
|---|---|
| `a15f371` | the G1 notice and amendments 7, 8 (unchanged) |
| `4cf042a` | recorder: the binary in each raw file; refused top-level notes; a process that ends |
| `b4e26eb` | pinned Fellowship in every tool; session replay of every step (conditions 3, 4) |
| `325f6f1` | corpus scripts: census, rules in four logics, divergences (conditions 1, 2) |
| `e0b05b7` | ILTP problems and replays in the other logics (the author's request) |
| `ee5da2f` | the kernel's certificates from the step traces (amendment 2) |
| `949345f` | the pin file |
| `7e39eb2` | the Mac Mini's build pinned beside the reference |
| `ab4d470` | SPEC, DIVERGENCES, the citation test |
| `cd1bd84` | ILTP generation reproducible (step budget, fixed order) |
| `53d495b` | SPEC: five source citations corrected |
| `4828836`, `ed45dbe`, `aae9e9c` | curation: one attempt per combination first; index and tables in the budget; cited certificates kept |
| `cc709fc` | census table: each row matched to its own record |
| this packet's commit | the regenerated corpus, CENSUS.org, EXAMPLES.org, tasks.org, this packet |

## 2. Fellowship builds, and which run used which (condition 4)

`kernel/reference-fsp.sha256` now pins two builds of the same sources (OCaml 5.5.2 on both):

| Build | SHA-256 | Machine |
|---|---|---|
| reference of G0 | `fd2f50b4113d93661c4e84deb5b9be303c869e234523d54eb24c746db8bd03e1` | MacBook (A18 Pro, macOS 27) |
| Mac Mini build | `0e4c7aa2e034d58f18a049ee63c5eae2f05eab08be59d512c3698a51d55b7d6f` | Mac Mini (M4, macOS 26.1) |

Why two: the author asked for heavy work on the Mac Mini; the reference does not start there
(built against macOS 27, it needs `dup3`, which macOS 26.1 lacks). The author chose (2026-12-06)
to build the same sources on the Mini and pin that build beside the reference, after showing it
answers identically: 1,596 attempts recorded with the reference were replayed over sessions on
the Mini build, every state field compared at every step, with no difference — the 390 of the
committed G0 subset and 1,206 of M1's census, rules, divergence and ILTP recordings
(`kernel/reviews/G1-mini-equivalence/`). `reference.py` accepts any pinned build, names it in
every report, and `build_corpus.py` refuses raw files recorded with an unpinned binary. The
review may prefer one binary; the alternative is to run everything on the MacBook.

Every run of this packet, with the build it used (`fd2f50b4…` the reference, `0e4c7aa2…` the
Mac Mini build):

| Run | Machine | fsp | Result |
|---|---|---|---|
| `make test` (`ACDC_FSP` pinned), before the last recorder changes | MacBook | `fd2f50b4…` | 5,085 passed, the 10 failures of G0, 24 skipped, 4 xfailed; 235.9 s |
| equivalence: session replay of M1's census, rules, divergence and ILTP recordings | Mac Mini | `0e4c7aa2…` (`--fsp`, before pinning) | 1,206 of 1,206 OK |
| equivalence: session replay of the G0 subset | Mac Mini | `0e4c7aa2…` (`--fsp`, before pinning) | 390 of 390 OK |
| ILTP generation twice, `PYTHONHASHSEED` 1 and 2 | Mac Mini | — | identical output |
| `make -o install kernel-corpus` | Mac Mini | `0e4c7aa2…` | 10 min 10 s; section 3 |
| `replay_cert.py --jobs 9 kernel/corpus-full` | Mac Mini | `0e4c7aa2…` | 17,991 of 17,991 OK; 4 min 59 s |
| `replay_cert.py --jobs 9 --compile kernel/corpus-full` | Mac Mini | `0e4c7aa2…` | 13,418 OK, 4,573 not replayed (they go on after a refusal), 0 failed |
| `replay_cert.py --jobs 9 kernel/corpus` (the committed subset) | Mac Mini | `0e4c7aa2…` | 690 of 690 OK |
| `replay_cert.py --jobs 2 kernel/corpus` | MacBook | `fd2f50b4…` | 690 of 690 OK |
| `pytest -n auto tests` with JUnit output | Mac Mini | `0e4c7aa2…` | 5,049 passed, the 10 failures of G0, 62 skipped (38: s(CASP) not installed there), 4 xfailed; 75 s |
| `pytest tests/test_corpus_src_citations.py tests/test_trace_to_cert.py tests/test_recorder.py` | MacBook | `fd2f50b4…` | 171 passed |

The suite run inside `make kernel-corpus` (recording, `FSP_BATCH_REPLAY=0`) also fails
`test_argument_batch_replay.py::test_argument_execute_preserves_final_next_error_special_case`: it
tests batch replay, which the recording configuration turns off. It passes in the plain run.

## 3. The conditions of G0

### 3.1 Refusal census (condition 1)

- Twelve scripts in `kernel/corpus-src/census/` provoke every refusal Fellowship can give to
  a command of the kernel's input: the steps `axiom`, `moxia`, `cut`, `elim` in all forms, `by
  default`, `idtac`, `next`, `prev`, `qed`; `declare`, `deny`, `theorem`, `antitheorem`, the
  logic switches, `discard`; sorts and referents; parse errors; the crash (`core.ml:334`) and the
  affine internal bug. 229 expectations, all met, recorded (the census runs on the Mac Mini
  build; during development on the reference too).
- `kernel/corpus/CENSUS.org`: 113 rows, one per (source line, message): message → source line →
  example command → the record (certificate id and step, or the id of the refused top-level
  command) → script line. Every row is matched to its own record (by script, enclosing theorem,
  message and occurrence); none lacks one.
- It starts from `kernel/tools/fellowship-message-fragments.txt`: of its 102 fragments, 50 occur in
  messages the corpus recorded and 52 are classified with a reason and a source line (interface
  text, human-mode printing, export, a step not ported, no raise site, the stdout warning of
  D-13, a success note); none is unclassified, which `census_table.py` checks.
- The raise sites are checked: `tests/test_corpus_src_citations.py` verifies that each of the 159
  lines the scripts cite returns the message's constructor (or forwards it); it found ten
  citations of the wrong line, now corrected. The unreachable messages are in SPEC Part D with
  reasons, among them `axiom`'s own `Need_args "one identifier"` (`tactics.ml:274`).
- Found on the way: the recorder did not record refused top-level notes (a late logic switch, a
  bare `declare`, `discard all` with an argument), so their rows had no certificate. Fixed, with
  tests.

### 3.2 Every rule in every logic (condition 2)

- Ten scripts in `kernel/corpus-src/rules/`, each run in `lk`, `lj`, `lk-minimal` and
  `lj-minimal` (40 runs): 1,728 expectations, all met, 98 of them refusals. Every expectation is
  what Fellowship answered when recorded; none is written as expected output by hand.
  `kernel/corpus/EXAMPLES.org` gives every theorem's certificate in each logic.
- The rows of the G0 review's section 3:

| G0 row | Examples |
|---|---|
| intuitionistic logic | every rules script in `lj` and `lj-minimal`; 4,397 `lj` attempts in each of full and minimal in `corpus-full` |
| minimal logic | the same in `lk-minimal`, `lj-minimal`; ex falso refused: `rules/05-constants.fsp:k3`, `:k4`, `09-classical.fsp:dne`, `:nc` |
| subtraction in intuitionistic logic | `rules/04-subtraction.fsp:s1`–`s4`, `:sl` (refused in `lj`) |
| `_T_` in intuitionistic or minimal logic | `rules/05-constants.fsp:k1`, `:k2`, all four logics |
| several names under one quantifier | `rules/06-quantifiers.fsp:q3`, `:q4`, `:q6`, `:q8`; `census/02-names.fsp:f4` |
| conjunction and disjunction as propositions | `rules/08-outside.fsp:o1`–`o3`; Fellowship's own steps for them, outside the fragment: `:x1`, `:x2` |
| an application as witness | `rules/06-quantifiers.fsp:q5` (`elim [f c]`) |
| `idtac` | `rules/07-sites.fsp:g3`, `:g4` |
| a hypothesis that shadows a theorem | `rules/01-identity.fsp:s1`, `:s2` |
| an axiom declared twice | `rules/01-identity.fsp:w1`, `:w2` |
| substitution that renames (tasks.org:3165) | `rules/06-quantifiers.fsp:q9`, `:q10` |
| accepted classically, refused intuitionistically | Peirce `rules/03-implication.fsp:peirce`; the cut's term premise `02-cut.fsp:cutr`, `:cutl`; the left subtraction `04-subtraction.fsp:sl`; `09-classical.fsp:dne`, `:nc`, `:cases` |

- Beyond the rules scripts: `logic_variants.py` replayed every recorded attempt of at most 40
  commands in the other three logics (12,156 replays): 12,132 distinct attempts come from
  them, 12,114 only from them, of which 4,354 are refused at a step (a classical proof in `lj`,
  ex falso in minimal logic) and 7,760 accepted or proved; and the ILTP corpus (section 7).

### 3.3 `replay_cert.py` (condition 3)

- Default: each attempt is replayed over a fresh session from its step trace; after every
  command the state is compared field by field with the recorded one (mode, focused goal, goals
  with hypotheses, conclusions and variables, term or its hash, errors, warnings, notes). A
  refusal is therefore checked at its step with its message, and so is everything before and
  after it; a command on which Fellowship ended must end it again.
- `--compile` is the by-hand path (`fsp -ascii -c` on `certs/<id>.fsp`): for a refusal it checks
  the step, the message and the term before it; an attempt that goes on after a refusal is
  reported as "not replayed", never as OK. The closing `discard theorem.` is a comment line, so
  the by-hand command of `kernel/README.md` ends cleanly; the `fsp < FILE` sentence is corrected.
- Results in section 2: the full corpus 17,991 of 17,991; compile mode 13,418 OK, 4,573 not
  replayed, none failed; the committed subset 690 of 690 on both builds.

### 3.4 The pinned binary (condition 4)

Every tool under `kernel/tools/` resolves Fellowship through `reference.py`: this checkout's
`wrap/fellowship/fsp` whatever `ACDC_FSP` says, `--fsp PATH` to run another binary on purpose
(then reported as not pinned), refusal of an unpinned binary, the hash and build printed in each
report. `bench/kernel-2026-12/` and `make kernel-corpus` use it too. Each raw file of the recorder
starts with the path and SHA-256 of the binary it recorded, and `build_corpus.py` refuses raw
files from an unpinned binary. Section 2 gives the hash of every run of this packet.

### 3.5 The review committed unchanged (condition 5)

`f1b2ba1` (at G0). For G1, the notice and amendments 7 and 8 likewise (`a15f371`).

## 4. SPEC.org

`kernel/SPEC.org`, read off `tactics.ml`, `core.ml`, `instructions.ml`, `main.ml`, `machine.ml`
with a line reference for each rule:

- **Part A** (the checker): data, environments, judgements and conventions (`fresh`, the new
  `fresh₁` of amendment 7, `==`, `≡`, Fellowship's substitution, the new `inst`), the rules for
  terms and contexts with their source and examples, statements, environment operations.
- **Part B** (the proof steps): the focus and goal numbering, then per step the term fragment,
  the new goals in order with their sequents, and the refusals with their source.
- **Part C**: lexer, grammar, Fellowship's printing; the kernel's explicit terms, commands
  written `<t:P:e>` and `<t::e>` (the author's decision, the symmetric syntax of
  `pres/mirror.py`: a proof `t:P`, a refutation `P:e`). With `:` as the separator the text syntax
  has no annotations on leaves or sites (they would make `<x:A:e>` ambiguous); those stay in the
  tuple trees.
- **Part D**: every refusal code, Fellowship's wording, error or note, the lines that raise it;
  the unreachable messages with reasons; the census table in `kernel/corpus/CENSUS.org`.
- **Part E**: the certificate (amendment 2) as `trace_to_cert.py` writes it, with the mark of a
  listed divergence; tuple trees; the M0 recording formats.
- **Part F**: what the reader infers (command formulas, the λ/`*`/pair readings, `~A` and `-A`,
  referent sorts, the root wrapper).

Rule, OCaml lines and example certificate per logic (from `kernel/corpus/EXAMPLES.org`; `acc`
accepted; ids shortened to 8 characters; each step of Part B makes the fragment of one row here,
and its refusals are in `CENSUS.org`):

| Rule or step | OCaml | Example | lk | lj | lk-minimal | lj-minimal |
|---|---|---|---|---|---|---|
| A.4 `x` | `tactics.ml:258-264`, `core.ml:19-23` (`search`) | rules/01-identity.fsp:t1 | `23ded3d2` proved | `c96efaab` proved | `2f76d896` proved | `64b39359` proved |
|  |  | rules/01-identity.fsp:t2 | `babc062a` proved | `6d2c131a` proved | `e28422f7` proved | `24224aaa` proved |
|  |  | rules/01-identity.fsp:t3 | `9f0b07d9` proved | `a534aa55` proved | `92f8683d` proved | `cb7e6ed5` proved |
|  |  | rules/01-identity.fsp:s1 | `e30b8346` refused | `e3b2ecb7` refused | `280811df` refused | `71b09237` refused |
|  |  | rules/01-identity.fsp:r1 | `928c9974` refused | `8b580208` refused | `fd69b9dc` refused | `3995b614` refused |
| A.4 `μx:A'.<t‖e>` with formula `P` | `tactics.ml:330-343` | rules/02-cut.fsp:c1 | `779b089f` proved | `e601dde9` proved | `97ed9068` proved | `691f62e3` proved |
|  |  | rules/02-cut.fsp:c3 | `255d9fb5` proved | `5511385a` proved | `0d5fdc45` proved | `34501992` proved |
|  |  | rules/02-cut.fsp:c5 | `da1bc2df` refused | `ddc0299e` refused | `0e624797` refused | `5cf040f5` refused |
|  |  | rules/02-cut.fsp:cutr | `7c765b2b` proved | `566f7d9b` refused | `d5824198` proved | `5376b7a6` refused |
| A.4 `λx:A'.t` | `tactics.ml:365-375` | rules/03-implication.fsp:mp | `33eb5a92` proved | `dd7ff6aa` proved | `edd20182` proved | `bb79b7de` proved |
|  |  | rules/03-implication.fsp:af | `deb7d8d4` proved | `e8375516` proved | `91109d86` proved | `a4d24a26` proved |
|  |  | rules/03-implication.fsp:af2 | `2ccad161` refused | `3c1f3608` refused | `ad399f6d` refused | `48f56dcf` refused |
| A.4 `e*t` | `tactics.ml:386-394` | rules/04-subtraction.fsp:s1 | `c6f21746` proved | `04938a0a` proved | `779995eb` proved | `87e9b8fc` proved |
| A.4 `λx:S'.t` (first order) | `tactics.ml:530-541` (one name); `:516-529` (all names at once: nested, each its own name, no substitution) | rules/06-quantifiers.fsp:q1 | `87660304` proved | `fafadd8a` proved | `7be0c598` proved | `d6a977f5` proved |
|  |  | rules/06-quantifiers.fsp:q2 | `5fe30aff` proved | `3cf32959` proved | `8923a62b` proved | `343ca383` proved |
|  |  | rules/06-quantifiers.fsp:q3 | `16f5809b` proved | `6adf8cbe` proved | `38fa32fb` proved | `0e873b04` proved |
|  |  | rules/06-quantifiers.fsp:q4 | `d57a5c57` proved | `8784549b` proved | `b1547aca` proved | `76382b54` proved |
|  |  | rules/06-quantifiers.fsp:q11 | `5c7103b7` refused | `ffd378a6` refused | `c1d7bdae` refused | `2db5ca55` refused |
|  |  | census/02-names.fsp:f4 | `68675c0a` refused | — | — | — |
| A.4 `(u,t)` | `tactics.ml:564-583` | rules/06-quantifiers.fsp:q5 | `b00caf53` proved | `dc24c958` proved | `574749a2` proved | `de27fcca` proved |
|  |  | rules/06-quantifiers.fsp:q6 | `03bb5c18` proved | `7b65bc30` proved | `8547ccbf` proved | `d96a5881` proved |
|  |  | rules/06-quantifiers.fsp:q10 | `4e420170` proved | `7831d02e` proved | `9d2c9870` proved | `2f46c2fb` proved |
|  |  | rules/06-quantifiers.fsp:q12 | `ed4471ed` proved | `464bfbde` proved | `f63ba429` proved | `295309eb` proved |
| A.4 `_T_` | `tactics.ml:622-623` | rules/05-constants.fsp:k1 | `6791a520` proved | `3a119ad7` proved | `b9e4ecdb` proved | `254f40aa` proved |
|  |  | rules/05-constants.fsp:k2 | `ab7831d1` proved | `7a4c6539` proved | `b808f438` proved | `76e8009e` proved |
| A.4 `?k`, `!k` | `tactics.ml:656-662` (`!k`); an untouched goal is `?k` | rules/07-sites.fsp:g1 | `077ebcad` refused | `0f2a6410` refused | `c40eb466` refused | `8cc9f9ee` refused |
|  |  | rules/07-sites.fsp:g3 | `c0595172` acc | `63bb3e4d` acc | `d30ce01d` acc | `3ea2980a` acc |
| A.5 `α` | `tactics.ml:261-262` (`axiom` on the left: conclusions only), `:284-291` (`moxia`: conclusions, then denials) | rules/01-identity.fsp:t5 | `c0c3f323` proved | `8a0064b4` proved | `1f06d531` proved | `9a1572ea` proved |
|  |  | rules/01-identity.fsp:u1 | `155af4c6` proved | `e8e1e4ae` proved | `041be7e2` proved | `a5639f86` proved |
|  |  | rules/01-identity.fsp:u2 | `dada3b50` proved | `d87c3dfc` proved | `a471f219` proved | `2a094939` proved |
|  |  | rules/01-identity.fsp:r2 | `64e22647` refused | `ca0c90c9` refused | `a249371f` refused | `d21cec0a` refused |
| A.5 `μ'x:A'.<t‖e>` with formula `P` | `tactics.ml:344-357` | rules/02-cut.fsp:c2 | `d15d9ef0` proved | `eba22207` proved | `ae1b43f1` proved | `b2f3b79f` proved |
|  |  | rules/02-cut.fsp:c4 | `57e5fa4a` refused | `846cbcd3` refused | `e32fef11` refused | `fa003cbd` refused |
|  |  | rules/02-cut.fsp:cutl | `1ba718af` proved | `4a572ab7` refused | `3d46c581` proved | `2e00629f` refused |
| A.5 `t*e` | `tactics.ml:377-384` | rules/03-implication.fsp:mp | `33eb5a92` proved | `dd7ff6aa` proved | `edd20182` proved | `bb79b7de` proved |
|  |  | rules/03-implication.fsp:peirce | `cf8dc503` proved | `de8312d2` refused | `b114c809` proved | `60d76764` refused |
| A.5 `λx:A'.e` (co-abstraction) | `tactics.ml:396-409` | rules/04-subtraction.fsp:s2 | `eba13670` proved | `8598ab9f` proved | `3a16d880` proved | `212cbd59` proved |
|  |  | rules/04-subtraction.fsp:s3 | `41432b92` proved | `7256f4f2` proved | `bd5e9c06` proved | `ebf64861` proved |
|  |  | rules/04-subtraction.fsp:s4 | `bcbc4056` refused | `ab37bf41` refused | `81fbd184` refused | `4f03498d` refused |
|  |  | rules/04-subtraction.fsp:sl | `a50d55fe` proved | `e4eb768b` refused | `c0ace97b` proved | `c5292cb1` refused |
| A.5 `u*e` (first order) | `tactics.ml:544-562` | rules/06-quantifiers.fsp:q5 | `b00caf53` proved | `dc24c958` proved | `574749a2` proved | `de27fcca` proved |
|  |  | rules/06-quantifiers.fsp:q9 | `6279e1d2` proved | `756fcc84` proved | `5608c651` proved | `41523137` proved |
| A.5 `(x:S').e` | `tactics.ml:604-618` (one name); `:588-603` (all names) | rules/06-quantifiers.fsp:q7 | `70a0ba1e` proved | `7f9843c9` proved | `34f4cfb0` proved | `63530cfe` proved |
|  |  | rules/06-quantifiers.fsp:q8 | `9b6a9d67` proved | `141d8703` proved | `3151457c` proved | `b3e06608` proved |
|  |  | census/02-names.fsp:g | `abe20b4d` refused | — | — | — |
| A.5 `_F_` | `tactics.ml:625-629` | rules/05-constants.fsp:k3 | `c0d64ffa` proved | `d3b315b4` proved | `d87ba557` refused | `9fa1c2e6` refused |
|  |  | rules/05-constants.fsp:k4 | `c2e4b6ea` proved | `420260b5` proved | `8c1aa4eb` refused | `b85e9f0d` refused |
| A.5 `k?`, `k!` |  | rules/07-sites.fsp:g2 | `64a94de4` acc | `00a01b73` acc | `de4151f3` acc | `b47bbfa4` acc |

What I could not settle from the source and the corpus, for the reviewer: the checker's own codes
for an ill-formed explicit term (a wrong annotation, a formula that does not match, a leaf of the
wrong category) are not Fellowship's, since Fellowship never sees such a term; SPEC names them
where they arise (`Affine_first_order_binder`, `cut_formula_unknown`) and leaves the rest to M3.

## 5. Amendments 7 and 8

**Amendment 7.** SPEC A.3 now has `fresh₁(x)` for the binders of first-order variables (`_`
refused first, with `Affine_first_order_binder`; `fresh(x)` keeps its exemption of `_` for the
binders of propositions) and `inst(Q n,ns:S, B; u) = (Q ns:S, B)[n:=u]`; the four quantifier rows of
A.4/A.5 and of B use them. DIVERGENCES D-15 and D-16 are marked as decided. The four scripts of
the notice are `kernel/corpus-src/divergences/01`–`04`, their commands unchanged, recorded as what
Fellowship does (every `qed.` accepted) with the kernel's verdict in a directive; their
certificates carry `verdict refused CODE at step N` and `divergence D-NN fellowship accepted …`
(SPEC E.1). With the corrected substitution, the wrong proof of `several-names-capture.fsp` is
refused at step 6 (`axiom k.`, Not_trivial: the goal is `R x y`), as the notice says.

**Amendment 8: the search for further cases of the same shape.** I went through every name test
and every substitution in the three files.

- *Tests that exempt a name.* `check_variable` (`tactics.ml:171-183`) is called at ten sites
  (cut, `λ`, co-abstraction, the conjunction pair, the four first-order sites, `focus`, `elim …
  in`) and inside `fresh_name`, which only the `~`, `/\` and `\/` steps use. It leaves out `_` and invisible bindings. `_` is never added at the binders of
  propositions (`:335-336`, `:348`, `:371`, `:405`): right there. At the four first-order sites
  it is added: D-15. Invisible bindings arise only from the `~` steps and `weaken` (`:483-508`,
  `:769`), both outside the kernel's input. `check_variable` does not look at `thms` or `mox`: for
  a hypothesis that is D-04 (it hides the theorem); for a first-order variable it is new, **D-17**:
  `elim ax.` binds a variable named like the axiom `ax`, and the term prints as `\ax:N.ax`, the
  leaf being the axiom. Sound in Fellowship (a proof leaf is never a first-order variable), but a
  reader that resolved names without their category would read it wrongly; SPEC A.4 now says a
  first-order variable is never a candidate for a leaf (`rules/06-quantifiers.fsp:q13`).
  `ensure_affine_absent_from_context` (`:161-165`) is the guard behind D-06's internal bug; it
  also fires on a `_` that D-15's steps add. In lj the dropped conclusions leave the fresh-name
  test too, so a name can be bound again inside the term premise; the term's scoping agrees
  (the inner binder shadows, the outer one is out of scope by Δ↓), so nothing follows.
- *Substitutions applied to a part of a node.* `prop_subst` is called at exactly the four sites of
  D-16 (`tactics.ml:533`, `:553`, `:573`, `:607`). Inside `prop_subst` (`core.ml:331-353`) a
  quantifier binding several names is handled whole: it stops if any of its names is the one
  substituted, and renames every captured name. But a renamed binder takes the first variant not
  free in the body, which can be another name of the same node when that name does not occur:
  `forall a,a2:N, R a c` with `c:=a` becomes `forall a2,a2:N, R a2 a`. The formula is equivalent
  (the outer binder is vacuous), so no wrong proof follows; but at the next instantiation
  Fellowship gives `forall a2:N, R b a` and amendment 7's rule `forall a2:N, R a2 a`: a further
  goal-text difference under D-16 (`divergences/06-renamed-name-repeated.fsp`). Whether the
  variant should also avoid the node's own names is a question for the author. The witness forms
  capture as the notice says, with only the goal's text changing
  (`divergences/05-several-names-witness.fsp`). `term_subst` and the metavariable instantiation
  (`instantiate_in_*`, `core.ml:676-740`) visit every child that can hold a site.
- *Not of the shape, noted.* In `lj` with minimal logic, refuting `A - B` from a proof of `B` under
  `A` gives any conclusion (`tactics.ml:396-409` with Δ↓ empty); read as `A ∧ ¬B` that needs ex
  falso. Fellowship warns that the reading fails in minimal logic (`:390`); with subtraction
  primitive it is the rule's definition. Not a wrong proof by Fellowship's own account; listed so
  the reviewer can judge.

No further case where Fellowship accepts a wrong proof was found.

## 6. DIVERGENCES.org

D-01 literal identity (the corpus's witness `6ab04fc0a3ae0e2f`), D-02 multi-name quantifiers,
D-03 leaf annotations, D-04 shadowing, D-05 sort expressions, D-06 `declare _`, D-07 the
predicate-variable crash (the only planned difference before G1), D-08 silent replacement, D-09
`/\`, `\/`, `~` refused, D-10 the steps not ported, D-11 `axiom` on the left and denials, D-12
error, note or another error by state, D-13 the stdout warning of `-` in minimal logic, D-14 the
initial logic, **D-15** and **D-16** (decided, the kernel stricter), **D-17** (found, copied), and
the defects outside the calculus (the batch hang, `fsp < FILE`).

## 7. The ILTP extension (the author's request at G0)

At G0 the author asked for refusals and test cases in intuitionistic and minimal logic,
suggesting TPTP. ILTP (Raths, Otten, Kreitz) is TPTP with intuitionistic statuses.

- `kernel/tools/iltp.py fetch` downloads `ILTP-v1.1.2-propositional.tar.gz`, checks its SHA-256
  (`4931b81f…`), and unpacks it into `kernel/third-party/` (not tracked). `generate` translates
  each problem into the implicational fragment (conjunction, equivalence, negation and
  disjunction in an antecedent removed by intuitionistically valid equivalences; a disjunction
  in a positive position is skipped), decides each part classically (G3c) and
  intuitionistically (Dyckhoff's G4ip, its proof returned as an LJ proof with cuts), with and
  without ex falso, within a budget of search steps, and writes each proof as a script run in
  all four logics, with the refutation of its negation beside it.
- 274 problems; 112 translated (162 skipped: a disjunction in a positive position 24, an
  expansion too large 30, too large 108); 137 parts. Against ILTP's statuses: 110 agree, none
  disagrees, 114 undecided (budget, or no status). 79 parts hold in all four logics, 41 only
  classically.
- 144 proofs (36 classical with ex falso, 43 classical without, 2 intuitionistic with ex falso,
  63 minimal intuitionistic) and 144 refutations of their negations; 86 proofs longer than 200
  steps are not written. 1,152 runs, 3,114 expectations, all met. Where my decision procedures
  say a statement does not hold in a logic, `qed` is expected refused there, and Fellowship
  refused it every time: 62 in `lj`, 286 in `lk-minimal`, 242 in `lj-minimal` (with ex falso
  refused). No case of Fellowship proving what the procedures call invalid.
- Generation is reproducible (two runs with different hash seeds identical); the first version
  used a time budget and Python's set order and was not.

## 8. Commands run and their results

Section 2 lists every run with its build and result. The corpus build on the Mac Mini, in
order (`kernel-corpus.log`):

| Step | Result |
|---|---|
| the suite with the recorder on | as the plain run, plus the batch-replay test (section 2) |
| `record_scripts.py` | 335 scripts, all exiting 0 |
| `run_corpus_src.py kernel/corpus-src` | 58 runs of 28 scripts; 1,982 expectations, 0 unmet |
| `iltp.py generate` + `run_corpus_src.py` | 1,152 runs of 288 scripts; 3,114 expectations, 0 unmet |
| `build_corpus.py` (base) | 16,779 attempts recorded, 5,877 distinct; 162 distinct refused top-level commands |
| `logic_variants.py` | 12,156 replays, 283,623 commands |
| `build_corpus.py` | 28,935 attempts recorded, 17,991 distinct (test 2,403; script 2,379; corpus scripts 310; ILTP 1,152; variants 12,132); 4,798 / 4,397 / 4,399 / 4,397 in `lk` / `lj` / `lk-minimal` / `lj-minimal` |
| `trace_to_cert.py` | 17,991 certificates, 0 failed; 6 marked as listed divergences |
| `curate_corpus.py` | 690 attempts, 4.96 MB: all 310 of the corpus scripts, every certificate SPEC or DIVERGENCES names, 388 of 393 feature combinations (the 5 left out are classical attempts of 36 to 85 steps whose traces do not fit) |
| `census_table.py` | CENSUS.org (113 rows, every fragment accounted for), EXAMPLES.org |

## 9. Deviations from the plan, with reasons

- **A second pinned build** (section 2): the author's decision; the plan pins one binary.
- **The explicit-term syntax** `<t:P:e>` / `<t::e>`: the author's decision during M1 (SPEC C.4).
- **The recorder changed** (`wrap/backends/record.py`): refused top-level notes (a late logic
  switch, a bare `declare`, `discard all` with an argument) were not recorded, so the census rows
  for them had no certificate; a refused `discard all` cleared the recorder's environment. Fixed,
  with tests. The wrapper's behaviour is unchanged.
- **The ILTP corpus and the logic variants** are additions the author asked for at G0; they are
  generated, not committed, except through the curated subset.
- **The census citations** are now checked mechanically (`tests/test_corpus_src_citations.py`);
  ten of them first pointed at the line that calls `check_variable` or at the message's
  printing, not at the line that raises it. Five source citations of SPEC were likewise off and
  are corrected (`53d495b`).
- **The curation** (`curate_corpus.py`): after the corpus scripts it now keeps every certificate
  SPEC or DIVERGENCES names (`6ab04fc0a3ae0e2f` had dropped out), then one attempt per feature
  combination, then the rejections (those of the logic variants last); the index and the tables
  count towards the 5 MB. G0's subset covered all its combinations; this one 388 of 393.
- **ILTP generation is reproducible**: a step budget and a fixed order replace a time budget and
  Python's set order (`cd1bd84`).

## 10. Open questions for the review and the author

1. The second pinned build (section 2): accept, or run everything on the MacBook.
2. D-16's repeated name: should Fellowship's fresh variant also avoid the node's own names?
   (Goal text only.)
3. D-17: should a first-order binder be refused when it takes a theorem's or a denial's name?
4. Carried from G0: the Rocq exporter's scope (G0 review 5.1), the batch-hang task, `make test`
   pinning (`ACDC_FSP` in `~/.zshenv` points every worktree at `main`'s binary), the tracked
   binary, the licence of committing ILTP-derived scripts (the library is fetched and pinned,
   not committed; translated scripts appear in the committed subset only as recorded traces).
5. The checker's own refusal codes for ill-formed explicit terms (section 4), to be fixed in M3.

## 11. Findings outside the plan

- The Mac Mini's Homebrew Python 3.15 cannot load `pyexpat` (it needs a newer system libexpat
  than macOS 26.1 has), so pip and `plistlib` fail there; I ran the Mini with a copy of the
  MacBook's uv CPython 3.12.12 inside the project directory, without installing anything.
- `make test`: on the Mac Mini build 5,049 passed, the same 10 failures as at G0 (six in
  `tests/minicourse/test_evaluation_course.py`, one in `test_sharing_course.py`, three in
  `test_unfold_exposure.py`), 62 skipped, 4 xfailed. `test_corpus_src_citations.py` was written
  after the copy to the Mini and ran on the MacBook (passed).
