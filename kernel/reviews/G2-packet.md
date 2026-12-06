# G2 packet for independent review

M3 implementation on `kernel-rewrite`, 7 December 2026. The review range since G1 is `80ffb9d..9cb131c`. M3 itself is `3a03e1b..9cb131c`. The previous implementer, Claude Opus 5.5, supplied the explicit checker at handoff. OpenAI Codex completed the reader, certificate command, regression tests and verification. The local task stays `DOING` until the independent G2 verdict.

The release checker accounted for 18,067 recorded certificates. Of these, 18,048 agreed directly, 11 exercised listed divergences, and 8 used the conjunction or disjunction rules excluded by D-09. All 18 reviewer certificates met their original expectations. All 20,000 generated propositional terms matched the live reference. [Run summaries](G2-evidence/verification.log)

## Rules and tests

The explicit rules are in [check.rs](../crates/aida-kernel/src/check.rs). The checker crate has 1,199 source lines under `src/`, uses the standard library, and forbids unsafe code. In the table, numbered scripts are in [corpus-src/rules](../corpus-src/rules/). Each script also checks Fellowship's response to the steps it contains. The certificate check covers the resulting terms and the available sent terms. A refused tactic is a separate step expectation.

| SPEC rule | Implementation | Check |
|---|---|---|
| A.4 variable | `Checker::term(Var)`, `leaf`, `Scope::lookup`, then `thms` | 01 identity, denial-as-term, bound-names-literal |
| A.4 right cut | `term(Mu)`, `cut_binder`, `formula`, `dropped` | 02 cut, formula-agrees, Peirce LJ/LK, rebinding LJ/LK |
| A.4 implication introduction | `term(Lam)`, `bin`, `annotation`, `fresh`, `with_hyp` | 03 implication, annotation-mismatch, direct wrong-connective test |
| A.4 subtraction introduction | `term(Sub)` | 04 subtraction, generated proof/refutation pairs |
| A.4 universal introduction | `term(LamFo)`, `fresh1`, `instance`, `with_var` | 06 quantifiers, bound-names-instantiated, D-15/D-16 boundary runs |
| A.4 existential witness | `term(Pair)`, `witness`, `instance` | 06 quantifiers, wrong-sort boundary cases |
| A.4 truth | `term(TrueIntro)` | 05 constants, direct `true` and `false` goals |
| A.4 obligation and delegation | `term(Site)`, `site` | 07 sites, sites-lj, sites-lk |
| A.5 context variable | `Checker::ctx(Var)`, `leaf`, `Scope::lookup`, then `mox` (D-06) | 01 identity, theorem-as-context |
| A.5 left cut | `ctx(MuTilde)`, `with_hyp`, `dropped` | 02 cut, formula-left-out, ex-falso-full/minimal |
| A.5 implication use | `ctx(Cons)`, `dropped` | 03 implication, Peirce LJ/LK |
| A.5 subtraction use | `ctx(CoLam)`, `with_ccl`, `dropped` | 04 subtraction, generated and dual terms |
| A.5 universal witness | `ctx(ConsFo)`, `witness`, `instance` | 06 quantifiers, D-16 captured and repeated names |
| A.5 existential binder | `ctx(Destruct)`, `fresh1`, `instance`, `with_var` | 06 quantifiers, direct wrong constructor and binder sort |
| A.5 falsity | `ctx(FalseElim)` | 05 constants, ex-falso-full/minimal, generated boundary cases |
| A.5 obligation and delegation | `ctx(Site)`, `site` | 07 sites, sites-lj, sites-lk |
| A.3 literal identity, binder annotations, substitution | `leaf` compares interned propositions, `annotation` uses `alpha_eq`, `instance` uses `inst` | bound-names certificates, direct alpha-equivalence and substitution tests, M2 live probes |
| A.3/A.6/A.7 freshness, logic, initial scopes, global declarations, referents | `fresh`, `fresh1`, `cut_binder`, `dropped`, `check_statement`, `Env`, `referent_env` | 01, 02, 06, 09, 10, peirce/rebinding LJ and LK, M2 sorts |
| F.1 missing formula | reader `command`, `synth_term`, `synth_ctx` | formula-left-out, formula-wrong-sides-agree, forced-leaf and explicit recheck tests |
| F.2–F.4 ambiguity, derived syntax, referents | reader `term`, `ctx`, `binder_sort`, `normalized`, `referent_env` | 06, bound-names-instantiated, 15 proof/dual pairs, M2 reader differentials |
| A.6/F.5 root | reader `read_body`, `recorded`, `proof_wrapper`, `refutation_wrapper` | 11 and 12 root-wrapper scripts, both origin modes, malformed wrappers, sent terms |
| D/E refusal paths, sites, D-09 | `child`, `evaluate`, `outcome`, `compare_sites`, `check_certificate` | every case below, 08 outside, false fragment marker on an accepted term |

[Reader](../crates/aida-elab/src/elaborate.rs) · [Certificate checks](../crates/aida-elab/src/cert.rs) · [Reader regression tests](../crates/aida-elab/tests/checker.rs) · [Direct kernel tests](../crates/aida-elab/tests/kernel_rules.rs)

## Reviewer certificates

Paths are one-based proof/context child positions in the printed term. The retained proof starts at 1 under a statement wrapper, the retained refutation at 2. `accepted strict` requires zero sites and zero discourse referents. The two open examples matched every recorded site field, including variable sets. The original `refused ?` in annotation-mismatch matched the concrete code below.

| Certificate | Actual result |
|---|---|
| annotation-mismatch | `refused AnnotationMismatch at 1` |
| bound-names-instantiated | `accepted strict` |
| bound-names-literal | `refused Not_trivial at 1` |
| denial-as-term | `refused Hyp_ccl_match at 1` |
| ex-falso-full | `accepted strict` |
| ex-falso-minimal | `refused Minimal_undef at 2` |
| formula-agrees | `accepted strict` |
| formula-is-a-sort | `refused Prop_kind at 1` |
| formula-left-out | `accepted strict` |
| formula-undeclared | `refused Undefined at 1` |
| formula-wrong-sides-agree | `refused Not_trivial at 1.1` |
| peirce-lj | `refused Hyp_ccl_match at 1.1.2.1.1.2` |
| peirce-lk | `accepted strict` |
| rebinding-lj | `accepted strict` |
| rebinding-lk | `refused Name_clash at 1.1` |
| sites-lj | `accepted` |
| sites-lk | `accepted` |
| theorem-as-context | `refused Hyp_ccl_match at 2` |

## Reference, corpus and generated inputs

| Run | Total | Direct agreement | Listed divergence | Outside fragment |
|---|---:|---:|---:|---:|
| Committed corpus | 708 | 689 | 11 | 8 |
| Full Mac Mini recording | 18,067 | 18,048 | 11 | 8 |

The runner checks the certificate file set against the corpus index. It compares rebuilt terms, site identities, sides, kinds, visible hypotheses and conclusions, sets of variables, and active propositions. It separately checked 1,850 sent terms in the full recording, including six refused sent terms. The subset contains 63 sent terms, three refused. The two new root scripts postdate this recording and were run independently on pinned Fellowship. All four expectations held.

The author approved two input distinctions during M3.

- A recorded wrapper has a verified `thesis` binder, return leaf, side and matching formulas. Its body can use a global axiom or denial also named `thesis`. Caller terms use F.5's free-name condition. Sent terms always use caller semantics. The two root fixtures close in Fellowship. Checking the same printed terms as caller cuts produces `Not_trivial` at 1.1.2 and 2.1 respectively.
- Eight Fellowship acceptances use a successful elimination of conjunction or disjunction. An introduction such as `(a,b)` contains no cut for the earlier recorder to flag. The step trace identifies the principal connective and step. Each certificate keeps its Fellowship verdict and gains a separate fragment field. Each of the eight produced an actual kernel `Outside_fragment` refusal. Using a conjunction or disjunction through an axiom remains in the fragment.

Two D-16 source directives distinguish replay from checking the term that Fellowship printed. In `12caf12d07a24df5` the recorded step expectation is `Not_trivial` at step 6. The explicit captured annotation is refused earlier with `AnnotationMismatch` at 1.1.1. In `8fbc73219d3c3823` the recorded goal has `forall a2:N,R b a`. Amendment 7 gives the kernel `forall a2:N,R a2 a` at site 1.1.1. The certificate retains both. Legacy corpora get the same supplemental fields from the source directives and traces at check time. Existing recorded verdicts and reviewer expectations were preserved. M3 adds no entry to DIVERGENCES.

The seeded generator builds a term and its Fellowship steps together, varies signatures, LK/LJ and full/minimal logic, then mutates a leaf or binder in odd-numbered cases with mutable slots. The oracle is Fellowship's first refusal or successful registration of the closed statement. Seeds 0–19,999 gave 10,148 strict acceptances, 4,946 `Hyp_ccl_match`, 2,356 `Name_clash`, and 2,550 `Not_trivial`. Another 256 boundary cases gave 30 strict acceptances, 34 `Minimal_undef`, 64 `Type_mismatch`, and 64 each for D-15 and D-16. The last two families explicitly require both the reference acceptance and the specified kernel refusal. There were zero unexplained differences.

Reference-free checks cover proof-variable renaming, unused declarations, an inferred cut printed and parsed again, direct checking of the explicit result, and all 15 existing proof fixtures paired with refutations constructed by `core/ac/duality.py`. All 30 closed.

## Mutation and growth

With cargo-mutants 27.1.0, 228 mutations produced 121 caught, 104 unviable builds, three timeouts and zero missed. The first run missed 46. Direct tests for alpha-equivalence, both operands of substitution, free names, constructor guards and scope reduced that to one. A well-typed lambda body for a subtraction goal isolated the last implication guard. Workspace tests are required because the direct and certificate tests use the reader crate. The workspace mutation configuration enables them for the reviewer.

Two timed-out changes to `Sigma::reset` replace `>` with `==` or `>=`. At an empty undo stack and a zero mark, the loop condition stays true and the pop cannot advance it. The third inverts the fresh-candidate test in `fresh_variant` and keeps searching when no later candidate is taken. Each hit the 20-second test timeout. The command exited with status 3 for timeouts on both runs, including the rerun with the workspace configuration. Unviable builds are reported separately. For example, a generated `Some(Default::default())` lookup requires a `Default` implementation for `PropId`.

The closed doubled-cut fixture met the ±25% growth criterion for k=4 through 9. Median time per node ranged from 28.523 to 32.929 ns, with five measured batches at each size. Pinned Fellowship accepted the six closed proofs. The larger end-to-end term, step latency and declaration targets have later gates. [Configuration and timings](../../bench/kernel-2026-12/REPORT.org)

## Reproduction

Run from the worktree root with the dependencies installed. `make kernel-check` runs Clippy with warnings denied, all 18 Rust tests, the release build, adversarial certificates, the subset, and the duality checks. `make kernel-reader` additionally runs the M2 parser, substitution, sort and live-probe checks. Both passed, as did formatting, 178 focused Python tests and 18 repository performance tests. The full Python suite result below is the archived M2 run.

```sh
export PATH="$HOME/.cargo/bin:$PATH" PYTHONPATH="$PWD" ACDC_FSP="$PWD/wrap/fellowship/fsp"
bin=kernel/target/release/aida-kernel
out=$(mktemp -d)
make kernel-check kernel-reader
cargo fmt --manifest-path kernel/Cargo.toml --all --check
.venv/bin/pytest -q tests/test_trace_to_cert.py tests/test_recorder.py tests/test_corpus_src_citations.py
make -o install test-perf
.venv/bin/python kernel/tools/run_corpus_src.py "$out/roots" kernel/corpus-src/rules/{11-root-wrapper,12-root-wrapper-antitheorem}.fsp
.venv/bin/python kernel/tools/check_corpus.py "$bin" kernel/corpus-full --log "$out/full.log"
.venv/bin/python kernel/tools/diff_fuzz.py "$bin" --count 20000 --jobs 4 --failures "$out/failures"
.venv/bin/python kernel/tools/diff_fuzz.py "$bin" --boundary --count 256 --jobs 3 --failures "$out/boundaries"
(cd kernel && cargo mutants -p aida-kernel -j 4 --timeout 20 --output "$out/mutation")
cargo build --manifest-path kernel/Cargo.toml --release --example check_chain
.venv/bin/python kernel/tools/check_growth.py kernel/target/release/examples/check_chain
git diff 3a03e1b..9cb131c -- kernel/tests/adversarial
```

The full corpus, 20,000-seed and boundary runs used the Mini release. Mutants rebuild local test binaries. The growth run used the separate Mini example. The subset, reader, adversarial, duality and focused runs used the MacBook toolchain and its pinned reference wherever the command needed Fellowship.

| Executable | SHA-256 |
|---|---|
| MacBook M3 release | `2da8f95c1ac6f126b4025b817b297933c3e05b81dd46359b5ee430d69126d112` |
| MacBook Fellowship | `fd2f50b4113d93661c4e84deb5b9be303c869e234523d54eb24c746db8bd03e1` |
| Mac Mini M3 release | `b4e2c28de47ff23bf395e5809f6797f86fffe71c00cb160a939e8c609e4daaf9` |
| Mac Mini Fellowship | `0e4c7aa2e034d58f18a049ee63c5eae2f05eab08be59d512c3698a51d55b7d6f` |
| Mac Mini growth example | `09611e065941b0b3d51bbb082eb1676ba92769cc4b95c1757a5245ec255cf4ca` |
| Mac Mini M2 release at `c8b39a0` | `b7ec09aecf3643741f3f578428ea062bd47455b0c0cb8fde5f5310926261bd0c` |

## Earlier gates and scope

| G1 condition | Evidence |
|---|---|
| 1–2. Specification corrections and divergence entries | `8f81af6`. The author's decisions on D-18 and D-19 were applied in `cc38d78`. |
| 3. Adversarial step scripts in corpus build | `5152464`, with recordings in `3a03e1b`. |
| 4. Sent terms with a separate verdict | `5152464` records them. M3 checks each as a caller term. |
| 5. Site kind from the term | `5152464`, `3a03e1b`, M3 site comparisons. |
| 6. Reviewer files and plan amendment first after G1 | `80ffb9d`. The M3 diff under `kernel/tests/adversarial` is empty. |

Decisions 12–18 are in `8f614ba` and `d369d70`. The exporter trial resumes in M4. The M2 checks included 20,000 generated texts per syntax family, 20,000 generated substitutions, 20,000 live probes, and 2,455,321 read/print fuzz runs in 600 seconds. Full-corpus replay gave 18,067 successful sessions and 13,488 successful compilations, with 4,579 ineligible for compile replay. The archived Python suite had 5,210 passes and the ten failures recorded on main. [M2 evidence and commands](M2-evidence/README.md)

Implementation differences for review:

- Substitution and sort inference live in the trusted crate because explicit quantified rules need them. Quantifier rules and goal-directed resolution of overloaded syntax landed during M3 to run the reviewer’s first-order certificate. M4 still owns its independent first-order audit and exports.
- The M2 printer parenthesises an ill-sorted application head and a co-abstraction ending in an existential destructor where Fellowship’s spelling loses the parse. SPEC C.3–C.4 record these cases.
- The M3 generator lives in Python so each seed produces both forms of input for one live comparison. It retains a failing seed and both inputs. Automated shrinking and random interactive step sequences are outside this run.
- Scope lookup uses a stack and a hash index with a visibility boundary. An open site copies visible bindings. The growth result is for closed proofs. Alpha-equivalence of distinct annotations traverses their structure.
- The user settled the wrapper origin and D-09 recording questions above. The exact human wording for `Affine_first_order_binder` and the optional Fellowship-compatible printer mode remain open as in the handoff. Reviewer assessment and unseen adversarial checks remain at G2.

## ILTP redistribution check

The pinned ILTP v1.1.2 propositional archive has SHA-256 `4931b81fcaacb96f3c5a118069658cd345903a3e3c834b08bf67f5d279673ee3`. Inspection covered the 274 problem members, nine document members and 64 other files. The archive, project website and first-order readme yielded no express permission to redistribute modified translations and corresponding traces. The project describes the connection as “All problems are represented in the standardized syntax of the TPTP library for classical logic.” [ILTP formulae](https://www.iltp.de/formulae.html) · [ILTP first-order readme](https://www.iltp.de/download/readme-ILTP-v1.1.2-fof.txt)

The TPTP ReadMe attributes copyright to Geoff Sutcliffe and Christian Suttner from 1993 onward. It permits attributed verbatim redistribution. It says “Distribution of any modified version or modified part of the TPTP requires permission.” The use conditions also call for identifying changes, naming the release and identifying each problem unambiguously. The available terms leave redistribution of translated scripts and their traces unresolved. The branch therefore keeps those files out of the committed subset and census, following `5152464`. The local full corpus can be regenerated from the pinned archive. [TPTP ReadMe](https://seetptp.tptp.org/file/TPTPWorld/TPTP/Documents/ReadMe) · [TPTP usage manual](https://tptp.org/UserDocs/ProblemLibraryManual/GettingAndUsing.shtml)
