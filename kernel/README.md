# kernel/ — the type-checking kernel that is to replace Fellowship

Work in progress on branch `kernel-rewrite` (worktree `../fellowship-mod-kernel`),
following `PLAN.md` (AI-written plan, Claude Fable 5.2, 2026-12-06) one milestone at a
time; each gate is reviewed in `reviews/G<n>-review.md` before work continues.

What is here so far (M0 through M4, and M5 in progress):

- `PLAN.md` — the plan; section 15 holds the amendments of the gate reviews.
- `SPEC.org` — the calculus the kernel checks, read off Fellowship's OCaml (M1).
- `DIVERGENCES.org` — Fellowship's behaviour that looks accidental, copied by version 1 and
  listed for the author (M1).
- `reviews/` — the packets the implementing model writes at each gate, and the reviews.
- `reference-fsp.sha256` records the M8 reference builds with the Rocq exporter repairs
  from plan items 12 and 32(d). The MacBook build (macOS 27) is `dcd3b491…` and the
  Mini build (macOS 26.1) is `24d0a5ae…`. Replay evidence is in
  `reviews/G6-evidence/reference/`. Earlier pins and runs are recorded at G0 and G3.
  Every tool runs this checkout's `wrap/fellowship/fsp`, whatever `ACDC_FSP` says, refuses
  to run if its SHA-256 is not pinned (`tools/reference.py`), and prints the hash and build.
- `corpus-src/` — corpus scripts written for the kernel: `census/` provokes every refusal
  Fellowship can give to the kernel's input, `rules/` exercises every rule and step in the
  four logic settings (`lk`, `lj`, `lk-minimal`, `lj-minimal`), `divergences/` holds the
  cases where the kernel's verdict or goals differ from Fellowship's by the author's decision
  (DIVERGENCES D-15, D-16). Each command may carry an expectation,
  `(* expect[LOGICS]: accepted | refused @FILE:LINE | TEXT *)`; a theorem may carry a
  divergence directive (SPEC Part E.1).
- `tools/` — the golden corpus and its checks:
  - `record_scripts.py` runs every tracked `.fspy` script with the recorder on
    (`ACDC_RECORD`, `wrap/backends/record.py`);
  - `run_corpus_src.py` runs the corpus scripts, recorded, and fails on an unmet
    expectation;
  - `iltp.py` fetches the propositional ILTP library (pinned by SHA-256, kept in
    `third-party/`, not tracked), translates its problems into the implicational fragment,
    finds classical and intuitionistic proofs, with and without ex falso, and writes them as
    corpus scripts run in all four logics (`corpus-full/generated/iltp/REPORT.org`);
  - `logic_variants.py` replays recorded attempts in the other three logics;
  - `build_corpus.py` turns the recorder's raw files into Fellowship scripts, step traces,
    an index, `refusals.jsonl` and `COVERAGE.org`; `curate_corpus.py` selects the
    committed subset;
  - `trace_to_cert.py` writes the kernel's certificates (`certs/<id>.cert`, SPEC Part E.1)
    from the step traces;
  - `census_table.py` writes `corpus/CENSUS.org` (every refusal with its source line and
    certificate) and `corpus/EXAMPLES.org` (every theorem of the corpus scripts with its
    certificate in each logic);
  - `replay_cert.py` replays the corpus through `fsp` and compares it with what was
    recorded;
  - `replay_engine.py` (M7) replays every recorded proof attempt through the kernel's
    proof-state engine, state by state (`wrap/backends/compare.py`), each difference counted
    under the divergence that explains it; `--trees` also compares, after every command, the
    engine's tree of its term with the wrapper grammar's reading of the printed term (plan
    item 34 c);
  - `random_steps.py` (M7) sends random step sequences, many of them wrong, to Fellowship and
    to the engine and compares them after every command;
  - `export_trial.py` runs the Rocq check of PLAN section 7 on accepted certificates
    (G0's driver; `--ids` reruns an earlier trial's certificates);
  - `triple_check.py` checks every accepted certificate of a corpus three ways (PLAN §6.8):
    the kernel on its closing, Fellowship and Rocq on the closed term's export, Vampire on
    its TPTP problem; `prover_check.py` runs Rocq and Vampire on kept files of a run, one line
    per check, to compare two machines;
  - `gen_fuzz.py` generates propositional and first-order terms with their steps and one
    mutation per odd seed, Fellowship the oracle (M4);
  - `compare_junit.py` compares the per-test outcomes of two suite runs.
  - `kernel_syntax.py` writes a wrapper proof term in the kernel's syntax (`<t:P:e>`, SPEC
    C.4), for the sent terms of the certificates;
  - `parse_diff.py` compares the kernel's reader with the wrapper's grammar
    (`core/ac/syntax.py`: the same trees) and with Fellowship's printing (byte for byte), on
    the traces and on generated text, and its command parser with Fellowship's;
  - `m2_checks.py` compares the kernel's substitution with `core/ac/prop.py` and with
    Fellowship's instances at `elim [t]` (recorded steps and live probes, fresh names
    included), and its sort and referent errors with Fellowship's.
- `Cargo.toml`, `crates/` — the kernel (Rust, GPL-3.0-only, written from SPEC.org):
  - `aida-kernel`, the checker: interned names, sorts, first-order terms and propositions,
    Fellowship's substitution and the instance of a quantifier (amendment 7), sort
    inference, the environment's declarations, and the explicit proof and refutation rules (SPEC A.3–A.6). Only `std`; no
    `unsafe`, no `unwrap`, `expect`, `panic` or indexing (clippy denies them);
  - `aida-elab`, the reader: lexer and parsers of Fellowship's command language and of
    printed propositions, sorts, terms and proof terms (Fellowship's `<t||e>` and the
    kernel's `<t:P:e>`), the printer (Fellowship's printing byte for byte), referent sorts,
    `~A` replaced by `A -> false`, Fellowship's wording of the refusals;
  - the reader also reads the wrapper's grammar (`wrapper.rs`, for the parser switch below):
    Lark's language exactly, with the wrapper's own tree (co-negation `-A`, annotated leaves
    and sites, `<t||e>` only, unicode spellings); nothing it reads is interned or checked;
  - `aida-kernel-py`, the Python module `aida_kernel` (PyO3, built into the venv by
    `make kernel`, which `make install` runs where cargo exists; plain cargo commands do not
    build it): `parse_wrapper_tree`, `check_direct`, `check_certificate`.  Every call runs on
    a thread with a 1 GiB stack, the interpreter released (plan item 23);
  - `aida-kernel-cli`, the `aida-kernel` binary: a line protocol for the tests
    (`parse`, `print`, `subst`, `inst`, `script`; see its source), `check`, and the audit's
    tools `close` (the closed certificate: sites, denials and referents as declarations),
    `steps` (the Fellowship script that builds a term) and `tptp` (the TPTP problem).
  `make kernel-reader` runs the Rust tests and lints and the comparisons on the committed
  corpus; `fuzz/` holds the `cargo fuzz` target `read_print` (run on the Mac Mini, nightly).
- `aida-kernel check FILE.cert ...` checks term verdicts, sites and sent terms. New recordings
  identify the Fellowship statement wrapper with `term-origin fellowship`. For an older
  recorded certificate use `check --recorded`. Sent terms always use caller origin.
  `make kernel-check` runs the Rust tests and lint, the adversarial certificates, the
  committed corpus, and strict proofs paired with their dual refutations.
  `tools/check_corpus.py` also handles a full corpus. `tools/diff_fuzz.py` compares generated
  terms with the pinned Fellowship. `tools/check_growth.py` replays each chain in Fellowship
  before timing the `check_chain` release example.
- `corpus/` — the committed subset of the golden corpus (at most 5 MB).
  `make kernel-corpus` regenerates the whole corpus in `corpus-full/` (not tracked)
  and the subset from it.

Replaying the corpus: `.venv/bin/python kernel/tools/replay_cert.py --jobs 6
kernel/corpus-full` sends every attempt again, command by command, from its step trace
(`traces/<id>.jsonl`) and compares each state Fellowship returns with the recorded one;
a refusal is checked at its step with its message, and so is everything after it.
`--compile` is the by-hand path: it runs `fsp -ascii -c` on each Fellowship script
(`certs/<id>.fsp`). Compile mode stops at the first refusal and does not parse
`discard theorem.` (the scripts write it as a comment), so an attempt that goes on after a
refusal is reported as not replayed there. To replay one script by hand:
`FSP_MACHINE=0 wrap/fellowship/fsp -ascii -c kernel/corpus/certs/<id>.fsp`.

## External tools

The audit's provers, the same Homebrew bottles on both machines (plan item 27):

| Tool | Version | MacBook (A18 Pro, macOS 27) | Mac Mini (M4, macOS 26.1) |
|---|---|---|---|
| Rocq | 9.3.0 (`rocq 9.3.0_1`, with `ocaml-findlib 1.9.8_6`, `ocaml-zarith 1.14_7`) | `/opt/homebrew/bin/rocq`, since M0 | `/opt/homebrew/bin/rocq`, since 2026-12-07 |
| Vampire | 5.1.2 | `/opt/homebrew/bin/vampire`, since M0 | `/opt/homebrew/bin/vampire`, since 2026-12-07 |
| OCaml (builds `fsp`) | 5.5.2 | Homebrew | Homebrew |

On the Mac Mini they were installed with `HOMEBREW_NO_AUTO_UPDATE=1
HOMEBREW_NO_INSTALL_UPGRADE=1 brew install rocq vampire` (prebuilt `arm64_tahoe` bottles;
nothing compiled; Homebrew's Python, broken there, is not involved), leaving OCaml 5.5.2 and
gmp 6.3.0 as they were; the M4 rebuild of Fellowship there reproduced
`d34ee5bd…`. Verified: `tools/prover_check.py` on nine kept certificates of the G3 triple
check (`reviews/G3-evidence/triple/unconfirmed/`: Rocq as exported and with the `ex_intro`
hint, Vampire on the problem and on the axioms alone) gives the same 32 results on both
machines, each as the triple check recorded it (`reviews/G4-evidence/mini-provers/`). From
M5 on, runs that need Rocq or Vampire (the triple check, the export trial) go to the Mac Mini.

## The wrapper's switches (M5, M6, M7)

The three are settings of a session (plan item 34 d): `setup_prover(backend=…, parser=…,
typecheck_route=…)` and `acdc --backend/--parser/--typecheck-route` set them for the sessions
made, the environment variables give the defaults, and a session keeps its settings for its
life; its debate sessions and the sessions an isolated script starts take them over.  So a
`fellowship` and a `kernel` session can run side by side in one process
(`tests/test_session_settings.py`).  The backend and the type-check route are read off the
session (`ProverWrapper.backend_mode`, `.typecheck_route`); the parser, which code without a
session at hand calls, through `core.ac.syntax.ROUTE`, which `ProverWrapper.settings()` sets
around each service call and each command of the interpreter.

- `ACDC_BACKEND=fellowship|kernel|shadow` (also `--backend`) — who executes the commands
  (`wrap/backends/`): Fellowship (the default); the kernel's proof-state engine in process
  (`aida-proofstate`, SPEC Part B and E.5; no Fellowship process is started, which the suite
  asserts for every test not marked `fellowship`); or both, Fellowship's answer used and every
  command's two states compared (`wrap/backends/compare.py`; a difference no divergence
  explains is written to the mismatch log and fails the test). The document's environment
  (`wrap/kernel_env.py`, SPEC E.4) is the engine's under `kernel`; under `shadow` it follows the
  commands and is compared with Fellowship's declarations after every `declare`, `deny` and
  `qed`.

- `ACDC_PARSER=lark|kernel|shadow` — who reads the wrapper's syntax (`core/ac/syntax.parse`,
  and so `Prop.parse` and `parse_proof_term`): Lark (the default and the reference), the
  kernel (`core/ac/kernel_tree.py`), or both, Lark's answer returned.
- `ACDC_TYPECHECK_ROUTE=replay|direct|shadow` — how `core/dc/typecheck.typecheck` (and
  `typecheck_shared`) checks an unfolded term: by Fellowship's replay (the default), by the
  kernel on a certificate built from the document (`direct_certificate`; the sites the kernel
  reports are compared with the term's, by kind, side and proposition, G4 condition 2), or
  both, the replay's answer returned.
- Under `shadow` a difference is written to `kernel/shadow-mismatches.jsonl` (or
  `ACDC_SHADOW_LOG`) and fails the test that caused it (`tests/conftest.py`);
  `ACDC_SHADOW_STATS` names a file for the counts of comparisons.  The parser's counts
  separate texts read alike from texts read to different trees; for the type check, one
  route accepting and the other refusing is a difference, and two refusals count their pair
  of codes without comparing them (G4 condition 6).  A difference recorded outside a test's
  body fails no test: after a run, the log file must not exist.
- `kernel/tools/route_mutants.py` compares the two type-check routes on wrong terms (each
  term both accept, changed in one place); every shadow run a packet reports goes with it
  (plan item 30).
