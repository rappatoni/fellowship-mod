# kernel/ — the type-checking kernel that is to replace Fellowship

Work in progress on branch `kernel-rewrite` (worktree `../fellowship-mod-kernel`),
following `PLAN.md` (AI-written plan, Claude Fable 5.2, 2026-12-06) one milestone at a
time; each gate is reviewed in `reviews/G<n>-review.md` before work continues.

What is here so far (M0 through M3):

- `PLAN.md` — the plan; section 15 holds the amendments of the gate reviews.
- `SPEC.org` — the calculus the kernel checks, read off Fellowship's OCaml (M1).
- `DIVERGENCES.org` — Fellowship's behaviour that looks accidental, copied by version 1 and
  listed for the author (M1).
- `reviews/` — the packets the implementing model writes at each gate, and the reviews.
- `reference-fsp.sha256` — the pinned Fellowship builds: the reference of G0 (built on the
  MacBook, macOS 27) and a build of the same sources for the Mac Mini (macOS 26.1), pinned
  after the corpus replayed on it without a difference (`reviews/G1-mini-equivalence/`).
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
  - `export_trial.py` runs the Rocq check of PLAN section 7 on accepted certificates;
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
  - `aida-kernel-cli`, the `aida-kernel` binary: a line protocol for the tests
    (`parse`, `print`, `subst`, `inst`, `script`; see its source).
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
