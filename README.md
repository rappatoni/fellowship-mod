# AIDA - Interactive Debate Assistant

`AIDA` is an implementation of `AC/DC` (`Argument Calculus/Debate Calculus`), a calculus for the construction, compilation and evaluation of arguments and debates. Its present manifestation is a Python experimentation environment with its own type-checking kernel (`kernel/`, in Rust), which has taken over the role of the
[Fellowship prover](https://github.com/theoremprover-museum/fellowship);
Fellowship stays available as an optional route (see *The kernel and the
Fellowship route*).
It provides a workflow for constructing, composing, evaluating, and rendering
arguments and debates as proof terms over a classical control-operator calculus.

The repository combines:
- the kernel (`kernel/`): the checker, the reader of the command language,
  the proof-state engine and the Python module `aida_kernel`
- the native Fellowship prover under `wrap/fellowship/` (optional)
- a Python wrapper (`wrap/`): the session that executes commands (on the
  kernel's proof-state engine, or on Fellowship in machine mode), the
  document it holds, the command syntax and its interpreter, the CLI, and a
  service layer with JSON output for programs
- the argument calculus and the debate compiler (`core/`)
- presentation layers (`pres/`) for proof terms and natural language

An earlier motivation/theory overview is available
[here](https://www8.cs.fau.de/ext/teaching/wise2024-25/oberseminar/slides-rapp.pdf).

## What is currently implemented

The current codebase supports:
- arguments and counterarguments recorded as blocks, statements proved or
  refined later, and Fellowship's own commands and tactics
- citation of registered arguments by name (`cite NAME`)
- the document graph: every registered argument contributes its edges, and
  conflicts arise by proposition identity
- debates: named, ordered selections of a document's arguments, open or
  closed, with checked moves (`attack`, `rebut`, `undermine`/`undercut`,
  `support`, `buttress`/`reinforce`, `undergird`)
- debate graphs, ADF labelling (via adf-bdd and BAss) and label-guided evaluation,
  skeptical or credulous, call-by-name or call-by-value
- natural-language rendering styles: `argumentation`, `dialectical`,
  `intuitionistic`, `vanilla`, `pruefschema` (German check list) and
  `checklist` (its English counterpart), and the `mirror` syntax
- sessions and documents, a service layer for programs, whole-document
  checks with source positions, and versioned JSON
  (see *Sessions and documents* and *The service layer*)
- first-order propositions and proof terms: `forall` / `exists`, sorts, and
  first-order terms, through parsing, type synthesis, replay and rendering
  (see *First-order logic* below for what is and is not supported)

## Status

The debate compiler - unfolding a document into a debate term, compiling
and labelling it, and evaluating it under a witness labelling - is the
main line of development. It covers the quantifier-free fragment,
derivation cycles included, and first-order debates whose sites are
closed statements (see *First-order logic*); it is still incomplete. Known gaps, each
tracked in `tasks.org`:

- **No transposition closure.** Strict edges are not yet closed under
  transposition, so there are no premise-attacks through strict edges.
- **Discourse referents are partial.** Referent debates run on the
  unfolded route only, and a lemma whose statement or content mentions a
  variable bound in its argument stays part of the argument instead of
  being a node in its context (tasks.org, `aida-referents-open-horns`;
  see *Discourse referents*).
- **s(CASP) import is partial.** The importer translates the positive
  parts of a justification tree; negation as failure and global
  constraints are not translated yet, some query shapes are refused, and
  a conjunctive query is narrowed to its first atom (scasp-aida's README,
  "What is not covered yet"). So an imported debate has one labelling under
  every semantics, and its agreement with s(CASP) does not yet test stable
  models (`aida-round-trip-equivalence-study` in `tasks.org`).

Smaller design questions are open as well.

`docs/minicourses/` holds six minicourses, each lesson by lesson with
exercises: `minicourse.org` (arguments, graphs and labels),
`minicourse-evaluation.org` (the evaluation pipeline),
`minicourse-sharing.org` (sub-debates shared by name),
`minicourse-first-order.org` (quantifiers, discourse referents,
instances, open choices and pronouns),
`minicourse-superdeduction.org`, `minicourse-api.org` (AIDA from a
program) and `minicourse-scasp-import.org` (the s(CASP) importer; a symlink
to the file in a scasp-aida checkout beside this one, pinned by the tests
there), and `glossary.org` explains their terminology. They are drafted by an AI agent, pinned by the tests under
`tests/minicourse/`, and still await the author's review.

## Requirements

- Python 3.11+
- `make`
- a Rust toolchain (`cargo`) to build the kernel's module `aida_kernel` and
  the two ADF solvers the debate labeller uses, `adf-bdd` and `BAss`
- for the Fellowship route only (optional): an OCaml toolchain to build the
  native Fellowship binary, and the Python packages `pexpect` and `lark`
  (the extra `fellowship`)

## Installation

### Local development install

From the repository root:

```bash
make install
```

This creates a local virtual environment in `.venv/`, installs the Python
package in editable mode with the extra `fellowship`, builds the kernel's
module (`make kernel` builds it alone) and the Fellowship binary (`make
fsp` builds it alone) at:

```text
wrap/fellowship/fsp
```

The build is native code (`ocamlopt`) wherever a native compiler is found;
without one it falls back to OCaml bytecode, with a message, which runs
several times slower (bench/perf-2026-11/REPORT.org). `head -c 2
wrap/fellowship/fsp` prints `#!` for a bytecode build.

You can then run:

```bash
.venv/bin/acdc --help
```

`make install` installs everything the suite tests, the Fellowship route
included. The kernel alone needs neither `fsp` nor `pexpect` nor `lark`:

```bash
make install-kernel
```

### Optional global install

You can also install the Python package globally with `pipx`:

```bash
pipx install .
```

The kernel's module is not on PyPI: build it into the same environment
(`maturin develop --release` in `kernel/crates/aida-kernel-py`, as `make
kernel` does). For the Fellowship route, install the extra (`pipx install
'.[fellowship]'`) and make sure `acdc` can find the native `fsp` binary via
one of the mechanisms below.

## The kernel and the Fellowship route

AIDA checks proofs with its own kernel (`kernel/`, kernel/PLAN.md): the
commands of a session run on the kernel's proof-state engine, in process,
the wrapper's syntax is read by the kernel's reader, and a debate term is
type-checked by the kernel directly. Three switches choose, per session
(`setup_prover(backend=…, parser=…, typecheck_route=…)` for a program;
for the CLI an option, which wins over its environment variable):

| switch | values (the default first) | CLI option |
|---|---|---|
| `ACDC_BACKEND` | `kernel`, `fellowship`, `shadow` | `--backend` |
| `ACDC_PARSER` | `kernel`, `lark`, `shadow` | `--parser` |
| `ACDC_TYPECHECK_ROUTE` | `direct`, `replay`, `shadow` | `--typecheck-route` |

`acdc --backend fellowship` keeps the old route whole: the commands go to a
Fellowship process, and unless set otherwise the wrapper's syntax is read by
Lark and a debate term is type-checked by replaying it through Fellowship.
It needs the native `fsp` (*Locating the Fellowship binary*) and the extra
`fellowship` (`pip install -e '.[fellowship]'`); without them the session is
refused with a message naming what to install. `shadow` runs both and
compares them (kernel/README.md). `make test-fellowship` runs the suite on
the Fellowship route, so it stays tested.

The background audit (*The background audit*) checks a sample of the
kernel's verdicts with Fellowship, Rocq and Vampire, where they are
installed.

## Locating the ADF solvers

Debate labelling (`label`, `evaluate`, `graph ... show`) is computed by
two third-party solvers for abstract dialectical frameworks:

- [adf-bdd](https://github.com/ellmau/adf-obdd) labels grounded, complete
  and preferred;
- [BAss](https://github.com/sybila/biodivine-bass) labels stable. It
  solves symbolically where adf-bdd tries every candidate model; on large
  graphs that is the difference between milliseconds and a timeout
  (`bench/stable-2026-12/`).

Neither is trusted on its own. `make install` builds both into `.venv/bin/`
via `cargo install`: adf-bdd at a pinned version, BAss at a pinned commit
(it has no releases), which `.venv/bass.rev` records. Each is resolved in
this order (`ADF_BDD_BIN` and `adf-bdd`, or `BASS_BIN` and `BAss`):

1. the environment variable
2. the active virtual environment's `bin/`
3. repo-local `.venv/bin/`
4. `PATH`
5. `~/.cargo/bin/`

Without adf-bdd, labelling refuses with a message naming this search
order: the in-tree labellers are cross-checks, not substitutes. Without a
working BAss (missing, failing its self-test, or failing a call), stable
labellings come from adf-bdd instead, with a warning; a BAss timeout is
not retried with adf-bdd, which is slower on exactly those graphs.

## The background audit

Results of untrusted components are re-checked now and then by an
independent checker, in the background (`wrap/audit/`). For the two ADF solvers, a sample of labellings is recomputed by the other solver
(stable from BAss by adf-bdd and vice versa; grounded, complete and
preferred from adf-bdd by BAss) and the model sets are compared exactly.

- A result is picked by a hash of what was labelled, 1 in 20 by default,
  so the choice is reproducible and nothing is checked twice. The session
  only writes it to a queue; a detached worker at the lowest priority does
  the check and exits when idle. A session never waits for it.
- Every outcome (agree, diverge, inconclusive) is appended to
  `audit.jsonl`. A divergence writes a report (`reports/ID/`: the ADF with
  its statements renamed, both solvers' models, the map back to the
  statements, `REPORT.md`) and an alarm.
- An alarm is reported once per process: a warning in the log and the CLI,
  and in the service a diagnostic from the logger `wrap.audit` whose
  message begins `audit_alarm:`. It stays until removed.
- `python -m wrap.audit` shows the queue, the latest outcomes and the open
  alarms; `python -m wrap.audit clear ID` removes an alarm.

Settings: `ACDC_AUDIT` (`on`, the default, or `off`), `ACDC_AUDIT_RATE_LABELLER`
(1 in N; `1` all, `0` none), `ACDC_AUDIT_DIR` (default
`~/.cache/acdc/audit`), `ACDC_AUDIT_TIMEOUT` (seconds per check, default
300), `ACDC_AUDIT_IDLE` (seconds before an idle worker exits, default 60).
The test suite runs with the audit off.

With `ACDC_AUDIT_ISSUES=github` the worker also opens one GitHub issue per
divergence in `ACDC_AUDIT_REPO` (default rappatoni/fellowship-mod, a public
repository) through the `gh` command line, labelled `audit-divergence`. The
issue carries only the anonymised ADF, both model sets and the versions,
never statement text. One-time steps: enable issues on the repository,
create the label, authenticate `gh`, set the variable.

### Kernel certificates

The kernel submits certificates from the direct type check, theorem registration and completed proofs checked by
`qed.` to the same worker. By default it selects one in 50 acceptances
(`ACDC_AUDIT_RATE_KERNEL`) and one in 200 refusals (`ACDC_AUDIT_RATE_KERNEL_REFUSED`).
The worker starts a fresh, pinned Fellowship, replays the original term, and compares
the reconstructed shape and open sites. A difference in acceptance raises an alarm.
What Fellowship reads is the certificate written for it: every quantifier over one
name (D-02), and a leaf whose proposition is the goal's only up to bound names
(D-01, where Fellowship compares literally) spelled out by the quantifier and
implication rules. Where such a difference lies below a conjunction, disjunction
or subtraction it cannot be spelled out; the Fellowship and Rocq checks are then
logged as not done, and the closing and Vampire still run.

For an acceptance, the worker also closes the proof by turning open sites into axioms.
It checks the closed term with the kernel and Fellowship, compiles Fellowship’s export
with Rocq, and asks Vampire for a countermodel. The Rocq rule excludes an axiom
or denial whose name collides with a symbol or first-order binder (D-17), and a
declared affine name `_` (D-06) or a constant used as a sort (D-05), which the
kernel itself now refuses to declare, so only certificates written before reach
the audit with them. It decides from the certificate before export. Every other Rocq refusal raises an alarm. Fellowship must accept
the closed term before it can write a file for Rocq. Rocq can therefore catch a
mistake shared by Fellowship and the kernel. If an invalid intuitionistic or
minimal proof claims a classically valid statement, only Fellowship can contradict
the kernel when it refuses that proof. The log identifies minimal
certificates whose closing required full logic. Vampire uses classical logic and
nonempty sorts, so confirmation is only a necessary condition. When the axioms
contradict, the worker retries with the axioms named in the closed term and records
whether they still contradict. Missing tools and incomplete checks are logged.

The audit's cost is bounded. Each tool it starts runs for at most `ACDC_AUDIT_TIMEOUT`
seconds (300) and in at most `ACDC_AUDIT_MEMORY_MB` of resident memory for its whole
process group (a tenth of the machine's memory by default), and the Fellowship check
takes on certificates of at most `ACDC_AUDIT_MAX_NODES` nodes (30,000, as the kernel's
reader counts a term; the k = 9 benchmark term, 30,663 by this count, is past it). Past a bound the part is logged as inconclusive
("timeout", "not checked: too large"), never as an alarm.

A divergence keeps the certificate, proof and tool transcripts in the local report.
The optional GitHub issue contains the audit identifier, logic, check verdicts, tool
versions and hashes. The issue hook defaults to off.

## Locating the Fellowship binary

Only the Fellowship route (`--backend fellowship` or `shadow`) and the
background audit run `fsp`. The wrapper resolves it in this order:
1. `ACDC_FSP`
2. `FSP_PATH`
3. packaged path: `wrap/fellowship/fsp`
4. repo-local path from the current working directory
5. `fsp` found on `PATH`

Example:

```bash
export ACDC_FSP=/absolute/path/to/wrap/fellowship/fsp
```

Persist on macOS / Linux:

```bash
echo 'export ACDC_FSP="/absolute/path/to/your/checkout/wrap/fellowship/fsp"' >> ~/.zshrc
source ~/.zshrc
```

Verify:

```bash
test -x "$ACDC_FSP" && echo "OK: $ACDC_FSP"
```

The test targets of the Makefile (`make test`, `test-all`, `test-perf`,
`test-tm`) do not use this setting: they run against the checkout's own
`wrap/fellowship/fsp`, so that a second worktree tests the Fellowship it
builds. To test another binary on purpose:
`make test TEST_FSP=/absolute/path/to/fsp`. A bare `pytest` still follows
`ACDC_FSP`.

On macOS, if a copied binary is quarantined:

```bash
xattr -d com.apple.quarantine "$ACDC_FSP"
```

## Running the CLI

### Interactive mode

```bash
.venv/bin/acdc --interactive
.venv/bin/acdc --interactive --load tests/demo/01_arguments.fspy
```

The prompt has readline line editing (emacs bindings) and a history file
(`~/.acdc_history`, or `ACDC_HISTORY`). A pasted block runs one line at a
time; lines starting with `#` are echoed as narration and lines starting
with `%` are ignored, as in scripts. `load "FILE".` runs a script inside the
session, in a new document: whatever the session held before is gone.
It prints what typing the file at the prompt would (see `--verbose`
under Script mode); `load silent "FILE".` runs it with a script's output.
A script loaded with `--load` or `load` stops at a `%stop` line,
so a demo file can hold its setup above the marker and the commands to
paste below it; `--script` runs the whole file. See `tests/demo/README.md`.

`save "FILE".` writes the session so far back as a script that `load`
runs again: the accepted commands, comments included. A command that was
refused or failed is left out, and so is every line of an argument block
refused at `dixi.`/`qed.` or abandoned with `discard theorem.`. `save all
"FILE".` writes every command, each failed one after a silent `%` line
saying why (`% refused:` and Fellowship's reply, one `%` line per line),
so loading it meets the same failures. A
`load "FILE".` line is written as itself, not as the file's commands. The
file name must be quoted when it contains a dot. `save` is not itself
written.

### Script mode

```bash
.venv/bin/acdc --script tests/debates.fspy
.venv/bin/acdc --script tests/debates.fspy --verbose
```

By default a script narrates through the logger and keeps Fellowship's
replies to itself. `--verbose` prints what interactive mode prints for the
same commands: each command after its prompt, as a terminal shows what
you type, Fellowship's notes and replies, the goals after every step of
an argument, and refusals in full. The steps of an argument go to
Fellowship as they come, as at the prompt, instead of being replayed at
`dixi.`. The run stops as a script does, at the first Fellowship error,
with `Stopped at FILE:LINE.`; the prompt would carry on.

### Via the Makefile

```bash
make cli ARGS="--help"
make cli ARGS="--script tests/debates.fspy"
```

### Preloading a script into interactive mode

`--load FILE` runs a `.fspy` script (strictly, stopping on the first error)
before dropping into the REPL. It can only be combined with `--interactive`:

```bash
.venv/bin/acdc --interactive --load tests/debates.fspy
.venv/bin/acdc --interactive --load tests/debates.fspy --prompt-on-error
.venv/bin/acdc --interactive --load tests/debates.fspy --silent
```

The load prints what typing the file at the prompt would, as `--script
--verbose` does; `--silent` gives it a script's output instead. On an
error or a refusal the load exits with `load: stopped at FILE:LINE.`
(with `--silent`, `load: stopped: FILE:LINE: ...`). With `--prompt-on-error` it opens the prompt where the script
stopped instead, inside the argument if it stopped in one, so you can try
the step again; the rest of the file is not run. The session goes on
from the load, so `save "FILE".` writes the loaded commands that were
accepted and what you typed after.

### Importing from other formalisms

`--import SOURCE_LANGUAGE SOURCE_JSON MODE [TARGET_FILE_NAME]` translates an
external proof/argument representation into a `.fspy` script. Importers are
separate packages that register under the `acdc.importers` entry point (see
`wrap/importers.py` for the contract); the s(CASP) importer is
[scasp-aida](https://git8.cs.fau.de/regass/explanations), source language `scasp`. `MODE` is either:
- `file` — write the translated script to `TARGET_FILE_NAME` (default:
  `SOURCE_JSON` with its extension replaced by `.fspy`) and exit
- `interactive` — translate to a temporary script, replay it strictly, and
  drop into the REPL with the result already registered

```bash
.venv/bin/acdc --import scasp path/to/proof.json file imported.fspy
.venv/bin/acdc --import scasp path/to/proof.json interactive
```

The script scasp-aida writes is a registered debate: the declarations it
shares with the document, then one `register debate` block. Inside a document,
`register debate NAME import LANGUAGE "SOURCE".` does the same without the
intermediate file, and reads the language's own files (an s(CASP) program) if
the importer offers them under `acdc.importer_sources` (see *Registered
debates*).

### Hammers: arguments constructed by an external reasoner

`hammer ISSUE with REASONER [presuming F1, F2].` hands the document's
declarations to an external reasoner and registers the arguments it
constructs for ISSUE and its contrary, with their debates, in the current
document. Declared literals and implications of literals are its strict
facts and rules; F1, F2 are formulas over the signature that may be
presumed (a literal a premise, an implication a defeasible rule); every
atomic proof and refutation may be presumed as well (assertion by success,
negation by failure). Hammers are separate packages registered under the
`acdc.hammers` entry point (see `wrap/hammers.py` for the contract); the
ASPIC+ hammer is the `tweety-aida` package (TweetyProject's reasoner),
reasoner `aspic`. A registration or move the document refuses is skipped
and noted in the reply.

```text
declare Bird, Penguin, Flies : bool.
declare bird : (Bird).
declare penguins_dont_fly : (Penguin -> ~Flies).
hammer Flies with aspic presuming Bird -> Flies.
```

## Logging and environment variables

### CLI logging

The CLI supports:

```bash
acdc --log-level DEBUG --log-file acdc.log --script tests/debates.fspy
```

You can also set the default log level with:

```bash
export FSP_LOGLEVEL=DEBUG
```

### What the pipeline's phases are

`evaluate ARG` runs eight phases. Each hands one artifact to the next, and at
`DEBUG` each prints the artifact it produced.

The phases are described below as they act on the *unfolded* debate term,
which is what defines them. The default route, `pipeline shared` (or
`FSP_PIPELINE=shared`), keeps the same debate as named sub-debates
instead, and each phase works on those (see the note after phase 5 and
`share ARG`); `pipeline unfolded` builds the term itself. The two give the
same graph, labels and normal form, up to the names of binders and the
numbers of sites; the unfolded route's cost grows with the number of
paths through the document graph.

1. **issue** — read the argument's own registered proof term and its issue, a
   (proposition, side) pair.
2. **unfold** — build the debate term for that issue out of the *document*
   graph: the issue's own site, wrapped in a support scaffold per deriving
   edge and an attack scaffold per edge deriving the contrary, with each
   edge's body expanded the same way. A demand for a statement that a binder
   in scope already stands for - an argument's own or a scaffold's - is
   captured by that binder instead of being expanded again, which is what
   makes this terminate. Every *exposed node* of a body - a declared axiom
   it applies, a lemma, a lambda: the horns of phase 4 - is expanded like a
   site: where it stands, the debate about its statement, with an
   obligation root, the statement's derivations stacked and the node's own
   on top if its argument has *primacy* (the entrypoint and a debate's
   moved arguments, their exposed nodes included); a node nobody engages
   stays as written; a node whose statement is bound in scope is the
   captured variable, with its own derivation kept on top of it under
   primacy (`subarguments default`), never (`share`) or always
   (`preserve`; `FSP_SUBARGUMENTS`). The labels never depend on that
   setting. Out: one proof term standing for the whole debate.
3. **typecheck** — replay that term through Fellowship as a throwaway theorem
   and compare what Fellowship rebuilds with what was sent, up to
   alpha-equivalence, site numbering and proposition spelling. This is the
   ground truth for the unfolder: if the registered arguments type-check, so
   must their unfolding. On a mismatch the log names the position in the term
   where the two shapes first differ. The replay is done one sub-debate at a
   time: each statement's debate is replayed once, with the sub-debates it
   cites left as open sites, and not again in the same document. That is as
   strong as replaying the whole term - what goes into a site has the site's
   type. (`~A` and `A -> false` are one statement, and one proposition for
   Fellowship too, which only ever sees the second; see *Negation and
   co-negation*.) `typecheck expanded` always replays the whole
   term, whose size grows with the number of paths through the graph. An
   exposed node whose statement is engaged is a sub-debate like a site's,
   so its debate is replayed once too.
4. **compile** — take the issue's argumentation framework from the document
   graph: the part reachable from the issue (the sources of every edge
   deriving a reached statement, and the contrary of a reached statement),
   for a debate the part of its own graph, which holds only its scope.
   Nodes are canonical propositions, hyperedges carry a name, a target
   statement and sources with their kinds, and statements get default
   markers. An argument's edge is compiled by the *horn rule*: its sources
   are the maximal subterms of its proof that do not carry its own
   continuation - its open sites, the declared axioms it applies (each a
   strict, source-less edge named after the axiom) and the lemmas it
   proves on the way (each an edge of its own, `NAME.μ1`, like a lambda's
   `NAME.λ1`); the spine, which carries the continuation, gets no edge. Out: the argumentation framework, printed as an indented tree.
   Until 2026-10-15 the framework was compiled from the unfolded term,
   finding the sub-arguments by matching *scaffold shapes*, the four
   support and attack shapes of the COMMA 2026 paper; that compiler
   (`compile_issue`) remains for an argument the document refused, and
   tests/test_issue_graph_from_document.py checks every unfolded fixture
   term against the document graph with it. The `issue-graph term`
   setting that selected it is retired (2026-10-16).
5. **strict** — read strictness off the term. A subterm is strict in the
   debate if it rests on nothing, that is, it has no open site. Where one wing
   of a scaffold is strict and the other is not, the scaffold is decided here
   and the losing wing is dropped; everything else is delayed. In: the
   unfolded term. Out: a rewritten, usually smaller term, plus a strict,
   source-less edge for every closed derivation the framework did not have.
   The issue graph is the framework of phase 4 plus those edges; they still
   come from the issue's own term, so they can differ between issues.

   `graph ARG` and `label ARG` need only the issue graph, and get it without
   building the unfolded term. The debate is kept as one definition per
   debate about a statement - a statement can have variants, such as the
   argument evaluated on top of its stack (see `share ARG`) - and phase 5
   runs on one *instance* of a sub-debate at a time: a statement together
   with the statements captured and cut in it, which is all that the copy
   of that sub-debate at a site depends on. Each instance is strictness-resolved (and compiled) once; a
   cited instance shows the scaffolds around it only whether a site is still
   open in it, which captured variables are still free in it, and whether a
   decision was made inside. The result is the graph the unfolded term gives
   (edges, default markers, labellings), with each edge once where the term
   has a copy per path.

   `evaluate ARG` goes on from there without unfolding either. In phase 8
   the witness labelling decides the scaffolds strictness delayed, top-down
   from the issue, and a cited sub-debate is written out only inside a wing
   that is kept; a wing that is dropped is never built. What is normalised
   has the size of the answer, not of the debate. Phase 2's artifact is then
   the debate as named sub-debates rather than one unfolded term.
6. **label** — compile one acceptance condition per statement and ask the
   ADF solvers for the labellings of the chosen semantics (adf-bdd, or
   BAss for stable). In: the issue
   graph. Out: conditions, and a numbered list of labellings, each mapping
   every statement to IN, OUT or UNDEC.
7. **witness** — pick the single labelling σ that will guide evaluation.
   Credulous picks the first labelling in which the issue is IN, the one that
   *witnesses* its acceptability; skeptical takes the statement-wise
   intersection of them all. Choosing σ once and resolving everything against
   it is the point: resolving each scaffold against whichever extension suits
   it would mix incompatible positions.
8. **sigma, normalise, classify** — write σ into the term (every occurrence of
   a statement carries its label, printed `A{IN}` or `{OUT}A`), resolve every
   scaffold σ decides, keeping one wing each, then name every site by its
   label - a site is a delegation if IN, an obligation otherwise - and reduce
   the result to a normal form, classified as an exception if it holds an
   uncaught clash, open if an obligation remains, and a value otherwise. A
   scaffold is decided by what its scion *stands for* in the term, its
   standing (`core/comp/standing.py`): a nested debate by how it comes out
   there, a captured root obligation of the debate being decided as unmet,
   the stack below the top as its own derivations; statement labels decide
   only presumptions. So a supporter never rests on its own statement's
   label, and an unfounded loop accepted credulously evaluates to the bare
   delegation of its statement (tasks.org, aida-judge-by-what-it-stands-for).

Two things the log makes visible that are worth knowing. The strict phase runs
**twice** per evaluation: once inside the issue-graph compilation to collect
the strict edges, which throws the rewritten term away, and once in evaluation
to get the rewritten term, which throws the edges away. And if the issue is not
in the document graph, the argument is evaluated as registered, skipping both
the unfolding and the type check.

What each level shows for the compilation–evaluation pipeline:

- `INFO` (default): the verdict of each command, and any decision that
  contradicts what you asked for. In particular, when no labelling of the
  chosen semantics accepts the issue, credulous evaluation falls back to the
  grounded labelling resolved *skeptically*, and says so.
- `DEBUG`: the stage-by-stage account, and **the artifact each phase
  produced**: the registered term, the unfolded term, both terms the type
  check compared, the compiled framework as a tree, the term going into and
  coming out of the strict phase with the strict edges it contributed, the
  acceptance conditions, every labelling in the canonical numbering, the
  chosen σ in full, the term entering normalisation and the normal form.
  Alongside them the decisions: which statements the unfolder expanded,
  captured or left open; every edge the compiler built; every scaffold the
  strict phase decided or delayed, with the reason; the witness chosen and
  why; the wing kept at each scaffold and whether the tiebreak decided it.
  The Fellowship replay's own chatter is silenced so it cannot drown this.
- `TRACE`: per-reduction-step lines with the rule that fired, the unfolder's
  scope and spine at each decision, the compiled conditions, the exported
  ADF and the solver's raw output.

### Explaining one evaluation

`explain ARG [MODE] [SEMANTICS] [BASE] [N|all]` takes the same options as
`evaluate`, runs it once, and prints that account grouped by stage without
changing the global log level, with the verdict last:

```
  unfold         A[t] expanded, site u1 (Deleg), 1 deriving edge(s)
  unfold           A[t] +support 'argA' (alt alt1)
  compile        edge 'argA' (supporter, defeasible) A[t] <- Q[t]:pres@u2
  strict         A[t] delayed for the labelling (neither wing is strict)
  label          stable gives 1 labelling(s)
  witness        [1] of 1 chosen, the first stable labelling accepting A[t]
  sigma          supporter A[t] is IN -> keep the supporter
  classify       VALUE
```

### Graph files

`graph ARG show` writes an image into the working directory and
open it. `ACDC_NO_OPEN=1` keeps the viewer shut; `ACDC_NO_RENDER=1` also stops
the writing, and `graph ... show` then logs an indented text view of the graph
instead, which is the more useful thing to have in a log. `execute_script` takes
`render_files=False` for the same effect on one script; the test suite sets the
environment variable for the whole session so a run leaves no files behind.

### Other environment variables

- `FSP_ECHO_NOTES` (default `1`, i.e. on) — set to `0`/`false`/`no` to
  suppress echoing Fellowship's informational notes.
The variables below that name Fellowship (`ACDC_TIMEOUT`, `ACDC_GRACE`,
`ACDC_TRANSPORT`, `FSP_BATCH_REPLAY`, `FSP_QUIET_REPLAY`) apply to the
Fellowship route only; the kernel's engine runs in process.

- `ACDC_TIMEOUT` (default `5`) — seconds one Fellowship command may take
  before AIDA warns and waits `ACDC_GRACE` (default `300`) seconds more; a
  command still unanswered then stops the prover, and the session refuses
  every later call (no reply is read out of step).
- `ADF_BDD_TIMEOUT` (default `120`) — seconds a solver (adf-bdd or BAss)
  may take for one labelling; beyond, the call fails with the error code
  `adf_bdd_timeout`, whose message names the solver.
- `ACDC_TRANSPORT` (default `pipe`) — how AIDA talks to Fellowship: pipes,
  where commands of any length work; `pty` restores the old terminal, whose
  lines are limited to 1024 bytes on macOS.
- `FSP_BATCH_REPLAY` (default `1`, i.e. on) — set to `0`/`false`/`no` to send
  each instruction of a recorded argument to Fellowship one at a time instead
  of batching them into fewer round-trips. Mainly useful for debugging replay
  issues.
- `FSP_QUIET_REPLAY` (default `1`, i.e. on; only applies when batch replay is
  also on) — set to `0`/`false`/`no` to keep Fellowship's per-instruction
  output during batched replay instead of suppressing all but the final one.

## Workflow overview

A typical wrapper workflow is:
1. declare prover resources
2. record arguments and counterargument; each joins the document graph
3. record debates over them, if a limited or ordered selection is wanted
4. graph, label and evaluate an argument, an issue or a debate
5. render it in one or more views

### Sessions and documents

A *session* is one proof-state engine with its settings (the backend,
parser and type-check route, `typecheck`, `pipeline`, file output); the CLI
holds one, and a server can hold several (`wrap/prover.py`,
`ProverWrapper`). On the kernel a session is an object in the process; on
the Fellowship route each has a Fellowship process of its own. A session
holds one *document* at a time (`wrap/document.py`): the declarations,
names, arguments, document graph, debates and caches.

- `new document [minimal] [lk|lj].` starts a new document: the engine is
  reset (`discard all.`) and the logic chosen - classical (`lk`, the
  default), intuitionistic (`lj`), or either without ex falso (`minimal`).
  Session settings survive.
- `lk.`, `lj.`, `minimal.` and `full.` choose the logic at the *head* of a
  document, before its first instruction (a script's first line, say).
  Later a change is refused - the logic is fixed at the first
  instruction, as Fellowship fixes it - and asking for the logic in force
  does nothing.
- A session starts with a classical document, and `load FILE` replaces the
  document with the file's.
- Debates are classical: in an `lj` or a `minimal` document the debate
  commands are refused. Arguments are not: whatever the document's logic,
  `dixi` holds a recorded argument to the pure level (see *Recording
  commands*).

### The service layer

For a program serving AIDA - the document UI, say - read
`docs/dui-integration.md`: sessions and concurrency, checking a whole
document (`Service.check`: one entry per command, with its span, status and
result), the queries, the JSON formats (`wrap/serialize.py`, described by
`wrap/schemas/aida.schema.json`), errors, and importing from s(CASP) with
provenance. `examples/http_adapter.py` is a runnable reference server.

`wrap/service.py` is what a program (a server for the document UI, a
notebook, a test) calls instead of the CLI. `Service.of(session)`
offers the documents (`new_document`, `load`, `inventory`), the settings,
the content (`command`, `register`, `record_argument`, `state`, `prove`,
`adopt`, `decorate`, `start_debate` / `move` / `close_debate`) and the
queries (`graph`, `label`, `evaluate`, `term`, `render`, `unfold`, `share`).
Each call holds the
session's lock, returns a result object - the graph, the labellings, the
normal form with its class and witness labelling - and carries the
warnings it logged as `diagnostics`; a refusal raises an `AidaError` with a
stable `code` and the stage that refused. The CLI prints these results.
`explain` and `expand` stay CLI-only, and proofs are recorded as whole
blocks. `Service.check(text)` replays a whole document and reports on every
command; `docs/minicourses/minicourse-api.org` walks through all of it.

## Command syntax

Scripts and the REPL share one syntax (`wrap/syntax.py`), run by one
interpreter (`wrap/interpreter.py`):

- **Every command ends with a `.`**, wrapper commands included
  (`evaluate tweety.`). A command may span several lines, and several may
  share one (`minimal. lk.`). The command lists below leave the final `.`
  out.
- **Every `.` outside double quotes ends a command**, so what contains dots
  is double-quoted: proof terms (`register t : B := "μx:B.<ax||x>".`),
  decoration templates and file names (`load "tests/demo/01_arguments.fspy".`,
  `graph d "out.dot" show.`). A single quote is an ordinary character
  (`A'`, the binder `μ'`).
- **Blocks:** `argument NAME : (PROP).` or `counterargument NAME : (PROP).`,
  then Fellowship tactics (and `cite NAME.`), closed by `dixi.` (or `cr.`,
  `case rested.`); a statement's proof, `prove NAME.` ... `qed.` (strict) or
  `dixi.` (registered either way); a debate, `debate ... : ISSUE.`, its
  moves, `cedat tempus.` (or `ct.`).
- **Fellowship's own commands and tactics** (`declare`, `deny`, `cut`,
  `axiom`, `elim`, `by default`, ...) pass through unchanged, but for the
  derived connectives in their propositions, which are elaborated (`~A` is
  sent as `A -> false`; see *Negation and co-negation*): Fellowship's
  parser stays their only grammar.
- **The wrapper's own tactics:** `tactic NAME [ARGS].` inside an argument
  (`core/dc/tactics.py`): `tactic neg` and `tactic coneg`.
- Lines starting with `#` are narration (shown), with `%` silent; `%stop`
  ends a script.
- Forms of the earlier syntax are refused with their replacement;
  `tools/migrate_syntax.py` rewrites old files.

## Interactive commands

Interactive mode accepts the commands of scripts. A command without its
final `.` asks for more with `...`; `exit` or `quit` leaves.

Syntax/prover errors are non-fatal in the interactive wrapper unless the wrapper
detects a machine-mode desynchronization. When Fellowship refuses a command or
a proof step, the REPL shows Fellowship's own reply - its message, then the
proof term and goals as they stand - without the machine block; a script logs
only the message.

### Recording commands

- `argument NAME : (CONCLUSION)`
  - begin recording an argument
- `counterargument NAME : (CONCLUSION)`
  - begin recording a counterargument (an argument against CONCLUSION)
- `dixi`, also `cr` and `case rested`
  - finish recording, execute the proof against Fellowship, and register it;
    if its body is closed, Fellowship also keeps it as a theorem, so
    `axiom NAME` cites it. The term must be an argument of the *pure level*
    (`core/dc/discipline.py`): an argument is linear (each continuation,
    bound by `mu` or a lambda-bar, used at most once, with no second such
    binder between), a counterargument dual-linear (the same for
    hypotheses, bound by `mu'` or a lambda), and neither holds a debate
    scaffold (a pure command `<mu v.c || mu' w.c'>`, `v` and `w` unused,
    whose halves share a variable). Otherwise `dixi` is refused with the
    variable named and nothing is registered. Peirce's law is refused as an
    argument; a refutation through a proved negation (`cut (~A) x. ...
    tactic neg. axiom.`) passes; debates stay classical (`adopt` brings a
    classical strict edge in as a theorem)
- `theorem NAME : (PROP).`, also `lemma`, `proposition`, `claim`, and
  `antitheorem`, `antilemma`, `antiproposition`, `anticlaim`
  - record a claim, and nothing more (see below)
- `prove NAME`, also `refine`, `argue`, `refute`, `dispute`
  - reopen a registered argument or claim where it left off; all five are
    synonyms and work for claims and counterclaims alike
- `cite NAME.` (inside a recording)
  - use the registered argument NAME at the focused goal; the term shows the
    name, as an axiom would
- `qed.`
  - end the recording and demand a strict witness; refused, leaving the
    argument as it was, while an obligation, a presumption or a defeasible
    citation remains open
- `discard theorem.` (inside a recording)
  - abandon the recording: nothing is registered and the name is free
    again (a refinement leaves the argument as it was before `prove`). A
    replay in which some step ends Fellowship's theorem is refused, never
    registered
- `adopt EDGE* as NAME`
  - make a strict edge found by unfolding, such as Peirce's thesis, a theorem
- `expand ARG`
  - print ARG's full term, with every cited argument's term grafted in
- `share ARG`
  - print the debate about ARG's issue as named sub-debates: the issue's
    term, then one `NAME[open sites] := term` line per sub-debate it cites

### Statements, refinement and citation

The wrapper owns the registry of every statement and argument, and Fellowship
keeps exactly the strict proofs. A name Fellowship knows is a strict axiom
everywhere, so it never holds a defeasible argument.

- **A statement only states.** `lemma foo : (A).` registers the claim as the
  maximally enthymemic argument `μfoo:A.⟨?1:A‖foo⟩`, which puts an obligation
  marker on A: A is claimed and owes a proof. It opens nothing, so claims can
  be collected first and proved later. Unlike in Fellowship, proof steps
  cannot follow it directly: write `prove foo.` first.
- **Proof steps belong in an argument.** Outside an argument block
  Fellowship has no theorem open, so a tactic, `next.`, `qed.` or `discard
  theorem.` there is refused - in the REPL, by the document check and by
  the service's `command` - and `save` leaves it out. After a statement the
  refusal points to `prove NAME.`.
- **Refinement.** `prove foo` reopens foo, replaying what it has so far, so the
  proof continues from its open goals, presumptions included. It ends with
  `qed.`, which demands a strict witness, or `dixi.`, which registers
  the result either way. Proving a claim is refining its enthymeme; any
  defeasible argument can be refined the same way. The result replaces the
  argument in place, keeping its position in registration order, and the
  document graph is rebuilt. When a refinement makes an argument strict, the
  arguments that cite it are replayed, and those that became closed are held
  by Fellowship too.
- **`axiom` is for strict content, `cite` for arguments.** `axiom NAME` always
  goes to Fellowship, which refuses a defeasible NAME. `cite NAME` uses any
  registered argument. A strict one Fellowship closes itself; a defeasible one
  closes the goal for the author and leaves Fellowship's goal open. Either
  way the term shows the name at that site, like an axiom, so terms stay
  readable as the library grows. The cited argument must conclude the goal's
  proposition, on the same side. A cited site is done: a later tactic that
  would land on it is refused.
- **Citation by name is late binding.** A citer means "the argument NAME as it
  now stands". The document edge of a citer has an obligation at the cited
  conclusion, which the cited argument's own edge meets; unfolding expands the
  citation like any obligation. Refine the cited argument and every citer
  follows. `expand ARG` computes the full term on demand.
- **Sub-debates are shared by name.** The debate about an issue brings in the
  debate of every statement it reaches. `share ARG` prints the debate biased
  towards ARG, as `evaluate ARG` evaluates it; it writes a sub-debate that
  is needed in two or more places once and cites it by name - the author's
  name where one argument or debate is about that statement, `anon_1`,
  `anon_2`, ... otherwise (a reserved prefix) - and leaves one needed once in
  place. A citation shows what its site does to the cited debate:
  `d[alpha -> !:A, B:?]` reads "d, with alpha capturing its delegation of A
  and its obligation B left open"; the header `d[...] :=` lists the sites the
  sub-debate rests on. Names are transparent: writing every definition back
  in gives the term `graph`, `label` and `evaluate` work on, which for now is
  still what they compute.
- **Adopting a discovered strict edge.** `graph ARG` can show strict edges,
  named with a trailing star, that the strict phase found in the unfolded
  term. Showing them changes nothing. `adopt s1* as peirce` replays the closed
  term stored on the edge with `qed.`, so Fellowship checks it again, and
  registers it as the theorem `peirce`.
- **Names are unique per document.** Sorts, declared axioms, statements and
  arguments share one namespace, checked before anything reaches the prover;
  `new document` starts a new one. Names starting with `typecheck_`,
  `theta_expand_` or `anon_` are reserved for the names the wrapper generates.
  A declaration holds its names only if Fellowship defines them: one it
  refuses - with an error, or with a note only such as `Symbol C undefined`
  or `B is a proposition, not a sort` (an axiom needs its parentheses:
  `declare r : (A -> B).`) - is reported as an error and takes no name.
- **Sessions start in LK.** Debates are classical, and a session starts with
  a classical document, so the type check of a debate never runs in LJ by
  accident.

### Rendering commands

A target is an argument or debate name, `issue :X` (X proved) or
`issue X:` (X refuted). An argument depends on its context: without
`TERM`, every command works on the debate term unfolded for it in the
current document (`unfolded`, the argument on top of its statement's
stack). `TERM` picks another: `registered` (the argument as registered)
or `evaluated` (the normal form of the last `evaluate`). The legacy
commands `reduce`, `normalize`, `render-nf` and `tree` are removed and
refused with their replacement, as are the terms `enriched` (now
`registered`) and `normal` (tasks.org, aida-unfolded-default).

- `render TARGET [STYLE] [TERM]`
  - print the term in a natural-language style (see *Render styles*)
- `render ARG|issue :X|X: [STYLE] shared`
  - print the shared debate: the root, then each named sub-debate once,
    cited by name wherever it recurs (see *Render styles*); a debate's own
    scope has no shared form yet and is refused
- `unfold argument NAME`, `unfold issue :X`, `unfold issue X:`,
  `unfold debate NAME`
  - print the debate term the pipeline builds

### Debate-graph commands

Every atomic argument you register (`argument ... dixi.`,
`register`) adds its hyperedges to one **document graph** for the whole
file; proposition identity is global to it, so a counterargument to Q
registered anywhere contests every use of Q. A debate (see *Debates*)
selects and orders arguments without adding an edge. `graph`, `label`
and `evaluate` take a name, read its issue,
**unfold** the document graph from that issue into a debate term
(cycles broken by capture: a demand for P inside a proof of P->Q is the
hypothesis, a demand for a refutation of P inside a proof of P is the
continuation; a captured presumption stays a presumption source of its edge, which is how a cycle is represented), compile that
term into the issue's debate graph, label it by an ADF semantics and
evaluate it under a witness labelling. `graph document` and `label
document` show the document graph itself. Every unfolded term is
replayed through Fellowship first - the type oracle: if the arguments
type-check, so must their unfolding - and refused with a one-line
message if the prover rejects it; `typecheck off` (or `FSP_TYPECHECK=0`)
skips the replay for production runs, and `typecheck expanded` (or
`FSP_TYPECHECK=expanded`) replays the whole unfolded term instead of one
sub-debate at a time. Debates are classical: their
scaffolds throw to a second conclusion, which LJ forbids, so the debate
commands are refused while the file is in `lj`. Derivation cycles are
admitted; `graph` reports which fragment (acyclic or cyclic) a debate
is in. First-order arguments take part as described under *First-order
logic*.

- `graph TARGET|document [all] [grounded|complete|preferred|stable] [skeptical|credulous] [decorated] ["FILE.dot"] [show]`
  - print the nodes, hyperedges and default markers of the target's issue
    graph (unfolded from the document) or of the document graph; write
    Graphviz DOT when a filename is given (double-quoted; any other word
    is refused); `all` shows a debate's whole scope
  - the labels drawn are the grounded labelling unless a semantics or a
    mode is named; a mode alone means evaluation's default, stable (or
    grounded, with a warning, where no stable labelling exists); the mode
    picks one labelling of a semantics with several, as
    `evaluate` picks its witness - skeptical (the default) the
    statement-wise intersection of its labellings, credulous the first
    that accepts the issue (else the grounded labelling; `document` has no
    issue, so credulous is refused there); the summary line `labels:`
    and the legend of the drawing name the labelling shown
  - every lambda is a subargument edge of its own; a subargument that
    captured a binder of an enclosing one records the capture as a source
    at that binder's statement, so the framework shows a sprung trap as a
    cycle; strictness is then read off the unfolded term and adds a strict
    edge (`NAME*`) for every closed derivation the framework missed
  - strict in the debate means the subterm rests on nothing, that is, it
    has no open site. A captured variable is a commitment the debate
    already made, whichever kind of site it replaced, so a self-attacking
    argument derives its conclusion. A clash rests on nothing either, so
    it decides a scaffold, but it derives its statement only from an
    inconsistency, so it claims no strict edge and surfaces as an
    `EXCEPTION` instead
  - `decorated` writes each node's proposition through the decorations
    (with English connectives) instead of as a formula, in the DOT file
    and the picture, and words its markings (`proof: IN · refutation:
    OUT` for `t=IN c=OUT`, `proof presumed` for `[t:p]`); a statement only
    whose refutation is in play is drawn as its negation ("it is not the
    case that ..."), so its fill, arrowheads and dashes read the right
    way round
  - the arguments the user wrote are numbered, so the course of a debate
    can be read from the drawing: "3. duty" on an argument's arrow or
    small box. For a debate the number is the order of first utterance
    (its moves); for an argument, an issue or the document it is the
    argument's place in the document. An argument that only presumes or
    owes its own statement has no edge; its number stands under that
    statement ("9. face_value"). Subarguments and declared axioms stay
    unnumbered
  - `show` renders the graph and opens it in the platform viewer; without
    Graphviz installed it prints an indented text view instead
  - the drawing (DOT file or picture) carries a legend of the symbols it
    uses: a sample of each edge style (role colour, strict, refutation
    source, proof or refutation derived) and the node markings
    (`[t:p]` and the like, the labels and their fill colours)
- `label TARGET|document [grounded|complete|preferred|stable]`
  - print the labelling(s) of the chosen semantics (default grounded):
    one `IN` / `OUT` / `UNDEC` per proposition and side; several
    labellings are numbered
  - a presumption delegates the onus of refutation to the other side, so
    a side carrying only a default marker does not contest a side that is
    actually derived: an argument for the contrary defeats a bare
    presumption outright, while two derivations still contest each other
    and a presumption's own default stays guarded
  - presuming *both* sides of one proposition means neither side holds
    the onus; that is reported as a warning and will become an error
- `explain TARGET [same options as evaluate]`
  - run one evaluation and print the pipeline's own stage-by-stage account of
    it, then the verdict; needs no change to the log level
- `evaluate TARGET [skeptical|credulous] [grounded|complete|preferred|stable] [cbn|cbv] [N|all] [favour]`
  - label-guided evaluation; options in any order, defaults skeptical,
    stable, cbn; prints the normal-form class (`VALUE`, `EXCEPTION`,
    `OPEN`) and the normal form, cached for `render TARGET evaluated`
  - the default semantics is stable, the founded reading: a statement held
    up only by an unfounded loop is OUT. Where no stable labelling exists
    (an odd cycle), the default evaluates under grounded and says so with a
    warning; a `stable` written out is refused there instead. Complete and
    preferred keep the coinductive reading of such loops; they are found by
    trying every candidate labelling, so asking for them warns when grounded
    leaves 10 or more statements undecided
  - in credulous mode `N` evaluates under labelling N of `label`, `all`
    under every labelling that accepts the issue, and `favour` prefers a
    witness in which the argument's own derivation is IN
  - credulous evaluates against one labelling of the chosen semantics in
    which the argument's issue is IN (if none exists, against the
    grounded labelling, resolved skeptically); skeptical against the
    intersection of all of them; the base strategy resolves only
    critical pairs that labelling leaves open
  - scaffolds are the COMMA 2026 paper's support and attack shapes (the
    context side mirrored), so on the proponent's side credulous is
    call-by-name and skeptical call-by-value; a defeated site holds the
    clash `mu alpha.< t || E >`, the paper's abort, and a normal form
    containing an uncatchable clash is an `EXCEPTION`
  - the sites of a normal form are named by their labels: `!IN:A` is a
    delegation (the opponent must refute A), `?OUT:A` and `?UNDEC:A` are
    obligations (A was not established under the mode)

### Registering proof terms directly

- `register NAME [strict] : TYPE := "PROOF_TERM"`
  - replay a hand-written proof term against Fellowship and register the
    result as a named argument, without going through `argument` /
    `dixi.`. The term is double-quoted: it contains dots. `TYPE` is the conclusion proposition; `PROOF_TERM` is
    parsed with the same proof-term grammar used elsewhere in AIDA (see
    *First-order logic* and `pres/` for term syntax). Without `strict`, the
    replayed theorem is discarded after the wrapper extracts the argument
    state; with `strict`, replay is finalized with `qed.` so Fellowship
    actually declares the theorem/antitheorem.

  ```text
  register tester2 : A := "μtester:A.<μelur:A.<1.1.1:B!*elur:A*_T_||elur1:(true-A)-B>||tester:A>".
  ```

  (from `tests/olon.fspy`, which also shows the `μ'`-headed dual form)

### Debates

A *debate* is a named, ordered selection of the document's arguments
(`core/dc/debate.py`): who said what, in which order, in reply to whom.
It is compiled on demand and never joins the document graph, so it adds
no edge and duplicates nothing.

```
debate pro|con open|closed NAME : ISSUE.
ARG.
[VERB] ARG TARGET.
...
cedat tempus.
```

- The **name** may not contain `__`, which separates a registered debate's
  name from the names of its own declarations and arguments
  (`DEBATE__name`, `wrap/prefix.py`).
- The **onus** says who opens: `pro`, an argument for ISSUE; `con`, a
  counterargument. The opening move must match it.
- The **scope** says what the debate hears. A `closed` debate is compiled
  from its moves' arguments only, together with every argument they cite
  (`cite NAME`): a limited debate, for an agent's limited knowledge, a
  counterfactual, a checklist or a transcript. An `open` debate hears
  the whole document. The strict store (declarations and theorems) is
  always in scope. Inside the scope conflicts arise by proposition
  identity, as in the document, so a move attacks or supports wherever
  its conclusion fits, not only at its target.
- A move **adds** ARG to the scope and **orders** the term, which is
  biased towards the debate's own arguments: it is unfolded for the
  opening argument (on top of the issue's stack, its sites as it wrote
  them), and at every statement the moved arguments stand above the
  others, the last uttered outermost, so judged first.
- A **verb** only checks the move. The target must be an earlier move with
  a node the mover's conclusion can reach, of the verb's kind:

  | verb | the target needs |
  |---|---|
  | `attack` | a node of the contrary of the mover's conclusion |
  | `rebut` | ... that is an obligation |
  | `undermine` (= `undercut`) | ... that is a presumption |
  | `support` | a node of the mover's conclusion |
  | `buttress` (= `reinforce`) | ... that is an obligation |
  | `undergird` | ... that is a presumption |

  A node is a site of the target's body (its subarguments included), its
  conclusion, which counts as an obligation unless the scope presumes
  it, or one of its exposed nodes - a declared axiom it applies, a lemma,
  a lambda - which `attack` and `support` reach (kind `derivation`), the
  verbs that name a site kind not. An intermediate conclusion on the
  spine of a curried application is no node, by decision. A generic
  argument, one about a referent (`P [?x]`), reaches a node at any
  instance of its conclusion: `undermine gen arg` holds if `arg`
  presumes the contrary of `P c`. Without a verb a move is not checked:
  a non sequitur is allowed and simply joins the
  scope.

Every command that takes an argument also takes a debate: `evaluate`,
`explain`, `label`, `render` (the debate's term, or `evaluated`),
`unfold debate NAME`. `graph NAME` shows what the debate's conclusion
reaches; `graph NAME all` shows its whole scope, non sequiturs included.
While a debate is being recorded these commands compile it as it stands.
The term is cached until the document or the debate changes.

While a debate is being recorded, the same commands on an *argument*
answer in the debate's context: the argument's debate is built from the
debate's scope, the argument on top of its statement's stack and the
moved arguments above the others, as in the debate's own term. A closed
debate refuses an argument it does not hear (move or cite it, or ask
after `cedat tempus.`); `share` and `render ... shared` are refused, the
shared form being the document's. The argument as registered
(`render ARG registered`) is unaffected, and an evaluation in
context is kept with the debate, not with the argument. A move by an
argument whose name is a verb or a projection keyword (`attacker.`,
`sub.`) is read as a move.

#### Registered debates

A debate can also be registered by its term, as a source-language
importer produces it (`aida-registered-debates` in `tasks.org`):

```
declare A, B, C : bool.              % what it shares with the document
register debate simple [legacy] : A.
declare H_A : bool.                  % its own: simple__H_A
declare b : (B).
deny h_H_A_B : (H_A-B).
term "μalpha9:A.<…>".
cedat tempus.
```

- Everything declared inside the block is the debate's own, sorts
  included, and is renamed `simple__x` wherever it occurs (`wrap/prefix.py`);
  the document then refuses any name starting with `simple__`. What the
  debate shares with the document is declared before the block.
- The debate lives in a Fellowship session of its own
  (`wrap/debate_session.py`), which holds its declarations and the
  document's declarations it mentions; the document's later changes do not
  reach it. The term is type-checked there and must prove ISSUE (onus
  `pro`) or refute it (`con`); it is not held to the argument discipline -
  it is a debate.
- `legacy` first rewrites the deprecated scaffold shapes older importers
  emit into the current ones (`core/dc/shapes.py`).
- The term is the debate's record: `graph`, `label`, `evaluate` and
  `render` answer from it, its graph compiled once and its evaluations
  kept. They show the debate's own names without the prefix, unless the
  short name is taken in the document too. A strict edge of a registered
  debate cannot be adopted.
- Its arguments are cut out of the term (`core/dc/extract.py`) and
  registered in its session as `simple__a1`, `simple__a2`, ... - the
  opening first, then each stack from the bottom - under the argument
  discipline; they are the debate's moves. `graph simple all` shows them.
  Compiled again they give the graph the term was compiled to. An argument
  the session refuses is reported, and the others stay.
- The arguments are unfolded again in the debate's session and compared
  with the given term (`core/dc/roundtrip.py`), literally up to renaming,
  sites counted as names. A difference is a warning naming the first
  place the two terms part; the debate stays usable. An importer's term is
  usually not in the unfolder's shapes, so it warns once; the term its
  arguments unfold to comes back unchanged.

An importer writes such a block itself:
`register debate NAME import LANGUAGE "SOURCE".` runs the importer for
LANGUAGE on SOURCE - its JSON, or a file of the language itself (an
s(CASP) program) if the importer reads one - and registers what it writes
into the document: the declarations the debate shares (a declaration the
document already has, identically, is reused; a conflicting one refuses
the import) and the `register debate NAME` block. A relative SOURCE is
read from the script's directory. The importer's provenance stays with
the debate, each argument's binders mapped to the source.

A registered debate is extended, not edited:

```
debate s3 extends simple.
deny nb : (B).                       % its own: s3__nb
register nb_arg : B := "μ'x:B.<x||nb>".
attack nb_arg simple__a5.
cedat tempus.
```

- The extension starts where its parent is - the parent's declarations,
  arguments and moves, in a session of its own - and the parent is not
  changed. An extension can be extended in turn.
- What it adds while it is recorded is its own, `s3__x`: declarations,
  `register`, and `argument ... dixi` blocks. Its terms and tactics name
  the debate's other names in full (`simple__b`); its own declarations may
  be named as written.
- A move names an argument of the debate (the parent's included), one the
  extension added (`nb_arg`), or a document argument, which is brought
  into the extension's session with the declarations it needs.
- `graph`, `label`, `evaluate` and `render` on an extension answer
  from its session, compiled in full from everything it holds.

## Script files (`.fspy`)

Script mode uses the same general command language as the interactive wrapper.
Representative examples live in `tests/*.fspy`.

Typical script commands include:
- Fellowship commands such as `lk.`, `declare ...`, `deny ...`, `qed.`
- wrapper recording commands such as `argument NAME : (P).` ... `dixi.`
- queries and rendering commands
- debates: `debate pro|con open|closed NAME : ISSUE.`, moves, `cedat tempus.`
- wrapper-only decoration commands such as `decorate NAME : "template".`

Lines starting with:
- `#` are echoed as user-facing comments
- `%` are silent comments

### Decorations

`decorate` commands attach wrapper-side natural-language metadata to names used
by renderers. They are consumed by AIDA's Python wrapper and are **not** sent to
Fellowship.

```text
decorate Bird : "@arg1 is a bird".
decorate Bird_list : "@arg1 ist eine \\sn{Liste}".
```

Templates are double-quoted, like everything else that may contain a dot,
and may contain positional placeholders: `@arg1`, `@arg2`, ... refer to the
arguments of a rendered proposition, so with the first line above the
proposition `Bird Tweety` renders as `Tweety is a bird`. A single-quoted
template is refused with its double-quoted replacement.

A decoration names a thing wherever it occurs: a constant inside a term,
and a function symbol, whose `@argN` are filled with its rendered
arguments. With `decorate interim : "an interim order to submit @arg1".`
and `decorate d_appl : "the application".` the term `interim d_appl`
renders as `an interim order to submit the application`, also in the
witness (`witnessed by ...`) and instantiation (`instantiated at ...`)
lines of a first-order proof.

A template uses JSON string syntax, which is also what the importers write
(with `json.dumps`). These characters must be escaped:

| Intended runtime character | `.fspy` spelling |
| --- | --- |
| backslash `\` | `\\` |
| double quote `"` | `\"` |
| newline | `\n` |
| tab | `\t` |
| carriage return | `\r` |

Thus the second line above stores the template `@arg1 ist eine \sn{Liste}`,
with one backslash.

## Important prover-side commands and concepts

AIDA relies on several Fellowship features beyond plain sequent proofs.

### `theorem` and `antitheorem`

At the prover level, theorem construction starts with commands like:

```text
theorem argA : (A).
antitheorem notA : (A).
```

The wrapper intercepts these: `theorem NAME : (P).` only states a claim, and
`prove NAME` opens its proof, which the wrapper replays and checks at `qed.`
(see "Statements, refinement and citation"). Scripts written in Fellowship's
own idiom, `theorem X : (A).` followed directly by tactics and `qed.`, need a
`prove X.` line after the statement. The blocks `argument NAME : (P).` and
`counterargument NAME : (P).` open the same kind of recording without stating
a claim.

### `deny`

`deny` introduces a named refutational resource that can later be used through
`moxia`.

Examples from the current test scripts:

```text
deny mA : (A).
deny r5 : (LowballOffer - BadNegotiations).
```

### `moxia`

`moxia NAME.` invokes a denied declaration inside a proof / counterproof.
This is part of the current counterargument workflow.

**`axiom` closes proof goals, `moxia` refutation goals.** `axiom x.` closes a
proof goal with a hypothesis or a theorem `x` stating the goal's proposition;
`moxia x.` closes a refutation goal with a conclusion or a denial `x`. Without
a name, each looks for one among them. Each is refused at the other kind of
goal, and the message names the other step (decided 2026-12-09, D-11 in
`kernel/DIVERGENCES.org`). The two stay distinct, so that the duality of
proofs and refutations is visible in every script. Fellowship let `axiom`
close either kind; `kernel/tools/axiom_moxia.py` rewrites a script written
that way (`--write` to change the files).

Minimal example:

```text
declare A : bool.
deny mA : (A).
antitheorem notA : (A).
refute notA.
moxia mA.
qed.
```

See `tests/moxia_antitheorem.fspy`.

### Affine variables

Affine variables and affine uses of binders matter operationally in this codebase.
They show up both in prover commands and in the semantics of reduction / debate
encodings.

In particular:
- some proof scripts use affine cuts explicitly
- affine behavior is relevant to attacks, defaults, and control-flow-sensitive
  reductions
- several tests cover affine and non-affine cases

Examples to inspect:
- `tests/affine_test.py`
- `tests/non_affine_test.py`
- `tests/test_affine_cut.py`
- `tests/test_affine_elim.py`

## First-order logic

AIDA reads and replays the first-order fragment of Fellowship: universal and
existential quantification, sorts, and first-order terms.

### Declaring a signature

```text
declare N : type.                       a sort
declare O : N.                          a constant
declare S : N -> N.                     a function
declare P : N -> bool.                  a predicate
declare ax : (forall n:N, P [n]).       an axiom
```

A predicate is applied with brackets on input — `P [x] [y]`, `Even [S (S O)]` —
and the prover prints it juxtaposed, as `P x y`. Both spellings are accepted
wherever AIDA reads a proposition.

### Proposition syntax

```text
f, g ::= true | false | x | ~f | -f | f g       atoms, negation, co-negation, application
       | f -> g | f - g                          implication, subtraction
       | forall x,...,y : s, f                   universal
       | exists x,...,y : s, f                   existential
```

Precedence, loosest first: `-`, then `->`, then `\/`, then `/\`, then `~`
and co-negation `-` (a `-` with no left operand), then application. Implication is right associative and the rest are left
associative. A quantifier body extends as far to the right as it can, so a
quantifier used as an operand is parenthesised: `(forall x:N, P [x]) -> A`.

Conjunction and disjunction are part of Fellowship but **not** of AIDA's
fragment: there are no proof-term constructors for them here, so a proposition
using them can be declared but not argued about.

### Negation and co-negation

Negation `~A` and its dual, co-negation `-A`, are the wrapper's own
connectives, defined as `A -> false` and `true - A`; a `-` with no left
operand is co-negation, between two operands subtraction. Fellowship never
sees either (`core/ac/derived.py`). Everything the wrapper sends - a
declaration, a theorem, a cut formula - has them elaborated to their
definitions, and a command in which one cannot be elaborated is refused
before it is sent. The wrapper keeps the user's spelling: a declaration, a
conclusion and the propositions of a term read back from Fellowship say
`~A` or `-A` where the user wrote it (`core/dc/spelling.py`). In the
document graph `~A` and `A -> false` are one statement, as are `-A` and
`true - A`.

A negation or co-negation the user wrote is decomposed by its own tactic,
not by `elim`, which is refused there:

- proving `~A`: `tactic neg.` (or `tactic neg h.`, naming the hypothesis
  `A`) leaves the refutation of `A` to do, and builds
  `λh:A.μz:false.<h||e>`;
- refuting `~A`: `tactic neg.` leaves the proof `t` of `A` to do, and
  builds `t*_F_`;
- proving `-A`: `tactic coneg.` leaves the refutation `e` of `A` to do,
  and builds `e*_T_`;
- refuting `-A`: `tactic coneg.` (or `tactic coneg x.`, naming the
  conclusion `A`) leaves the proof of `A` to do, and builds
  `λ̄x:A.μ̃z:true.<t||x>`.

These are the rules of the definitions, `A -> false` and `true - A`: the
term holds only Fellowship's own constructors, and each tactic is the dual
of the other. A tactic is several Fellowship steps and leaves the goals as
one Fellowship tactic would: its goals in place of the focused one, which
for `tactic neg` is where Fellowship's former rule for `~` left them, so a
later `next.` reaches the same goal. In minimal logic, with no falsum
eliminator, `tactic neg` is `elim y.` on the right and `elim.` on the left.
A proposition written `A -> false` or `true - A` is Fellowship's and is
decomposed by `elim`. `tools/migrate_negation.py` rewrites scripts written
for Fellowship's former `~`.

### Working with quantifiers

`elim` introduces a quantified goal and names the fresh variable; `elim [t]`
instantiates a quantified hypothesis at `t`. `focus` aborts the prover on a
first-order goal, so use its expansion — `cut (<prop>) name.` followed by
`axiom <name>.` — which is what `focus` is defined as anyway.

```text
lj.
minimal.
declare N : type.
declare O : N.
declare P : N -> bool.
declare ax : (forall n:N, P [n]).

theorem fo_forall : (P [O]).
cut (forall n:N, P [n]) th.
axiom ax.
elim [O].
moxia.
qed.
```

Worked examples: `tests/fo_forall.fspy`, and `tests/fo_exists_forall.fspy`,
which proves `(exists y, forall x. P x y) -> (forall x, exists y. P x y)` and
exercises every first-order proof-term constructor.

### First-order debates

First-order arguments take part in debates on both routes, the shared (the
default) and the unfolded (decided with the author 2026-10-16; tasks.org,
`aida-first-order-reduction`; examples in `tests/first_order/` and
`tests/discourse/`):

- A statement is a proposition up to renaming of bound variables:
  `forall x:Animal, Bird [x] -> Flies [x]`, its instance
  `Bird [tweety] -> Flies [tweety]` and `Flies [tweety]` are three
  statements, linked only by an argument that instantiates the first.
- A binder meets a site only for the identical statement: a presumed
  `forall x, Ab [x] -> false` does not meet an owed `Ab [tweety] -> false`.
  Owe the universal and instantiate it instead.
- A general rule stands or falls as one statement. Instantiating it
  (`elim [tweety]`) is a step of the argument, not a point of attack: an
  exception for one individual has to refute the rule itself. A generic
  argument about a referent, `gen : P [?z]`, is the other kind of rule:
  an exception at `c` defeats its instance `P c` only (see *Discourse
  referents*, `tests/discourse/counter_instance.fspy`).
- A site under a binder is a statement in its context: `Wings [x]` owed
  under `forall x` is `[x?:Animal] ⊢ Wings x?` (see *Discourse
  referents*). A lemma whose statement mentions such a variable is part
  of its argument, not a node of its own.
- An instantiation `elim [tweety]` or an existential's witness on the
  spine of an argument is a step of it. Off the spine, where the cell or
  pair is a part of its own, it is a node like any other part (the
  horn rule, 2026-10-22).
- Evaluation has two more rules, both strict: a universal introduction
  meeting an instantiation substitutes the instance
  (`<λx.t || u * e> → <t[u/x] || e>`), an existential's witness meeting its
  elimination likewise (`<(u, v) || (y).e> → <v || e[u/y]>`).

### Discourse referents

A discourse referent `?x` is a pseudo-constant local to an argument
(decided with the author 2026-10-20 to 2026-10-22; tasks.org,
`aida-discourse-referents` and the `aida-referents-*` tasks; examples in
`tests/discourse/`). It lets an argument fill a site that depends on a
variable bound elsewhere, which makes classical first-order debates such
as first-order Peirce and the drinker paradox arguable without presuming
a classical principle.

- **Import.** An argument states its referents in its referent
  environment: `argument sup : [?x:Pub] (Dr [?x] -> false).` The
  environment can be left out when the conclusion mentions every
  referent. Fellowship infers the sorts, holds the referents in the
  theorem's goal environment and refuses `qed` on such a theorem, so no
  referent is ever registered; `dixi` keeps the argument.
- **Two kinds of referent.** A referent the conclusion mentions is a
  *parameter*: whoever uses the argument fixes it. A referent only the
  body uses, at `elim [?x]`, is the argument's *open choice* of an
  individual; it needs the explicit environment.
- **Onus.** `?x` owes an individual, `!x` presumes one exists. No
  *sort node* `exists x:foo, true` is generated (since 2026-11-27,
  tasks.org aida-referents-no-sort-node): the declared constants of a
  sort are read from the declarations, and an argument that the sort is
  empty is an ordinary attack on the existential, written by the critic.
- **Contexts.** Every site exports its context: the variables binders
  introduced above it and its argument's referents. `Wings [x]` owed
  under `forall x` is `[x?:Animal] ⊢ Wings x?`; presumed, it reads
  `[x!:Animal] ⊢ Wings x!`. The sigil after a name marks a variable a
  binder introduced, with the onus of the statement; a referent keeps its
  own sigil in front. A statement about an argument's open choice is that
  argument's alone: `interpretation1`'s `farmer ?u` is never another
  argument's `farmer ?x`. `graph` shows every node with its context.
- **Instances.** A statement with parameters, or with variables a binder
  introduced, covers every statement that is it with terms for them:
  `beat ?x ?y` covers `beat conrad peter` and `beat ?x conrad`. Matching
  is one-sided, so `beat ?a ?a` does not cover `beat conrad peter`.
  Whatever derives or contests a generic statement bears on each of its
  instances, its argument read at that instance; an attack on an
  instance bears on that instance only. `graph` draws an edge from each
  generic statement to its nearest instances.
- **Witness scaffolds.** Where an argument names its own open choice,
  the debate tries individuals for it: a support scaffold at the
  quantified statement whose root is the open choice itself and whose
  alternatives are, bottom first, declared constants, the `!` open
  choices of arguments registered earlier (those without parameters),
  then the variables binders introduced in scope, the innermost on top.
  The kept alternative is the top one that stands. A `?` choice is never
  tried. In `tests/discourse/witness_import.fspy`, `w` proves
  `exists x, Q x` by its own choice `?x`, and under `a`'s `forall y` with
  `h : Q y` the alternative `(y, h)` closes it.
- **Indefinites and pronouns.** The two sigils differ in where an
  argument's own onus goes. `!w` ("a man whistles") presumes an
  individual of its own: an alternative wins only where its statement is
  argued of that individual elsewhere, so an indefinite stays new unless
  identified by argument. `?w` ("he whistles") owes the individual: each
  alternative's sites keep the kind the argument wrote, so its
  `by default` holds of whoever answers. In
  `tests/discourse/anaphora.fspy` ("A plumber walks. A knight walks. He
  whistles.") `he_whistles` keeps the knight's reading alone; in
  `anaphora_silent.fspy` the knight's reading is contested and the
  pronoun falls back to the queen. A reading borrowed from another
  argument presumes its individual exists, as its owner's choice does. A
  resolution supports nothing outside the pronoun's own argument yet
  (tasks.org, aida-referents-anaphora-export).
- **Knowledge against a reading.** A reading's statement is no node of
  the document, but it meets a generic argument as the document's own
  instances do: a presumption asserted of a generic statement covering
  it, and a generic argument placed there with the premises it presumes.
  In `tests/discourse/self_biting.fspy` ("A farmer has a donkey. He bites
  him.") `he_bites_him` alone resolves both pronouns to the donkey;
  `no_self_biting : [!z:iota] bites [!z] [!z]` by default contests the
  reading `bites !donkey !donkey` (both sides UNDEC, an onus conflict),
  and the second pronoun falls back to the farmer. Argued from a presumed
  premise (`self_biting_argued.fspy`), the knowledge defeats that reading
  (tasks.org, aida-referents-anaphora-knowledge).
- **Weakening.** What bears on a statement bears on it in every larger
  context: closed supporters and counterarguments of `E` reach
  `[y?:Pub] ⊢ E` (dotted grey `weakening` edges in `graph`), and a binder
  of `E` in scope captures it. A site stating an argument's own claim
  under a binder is therefore captured by the claim's own binder.
- **An uncaught referent.** A normal form that still mentions an open
  `?x` is no value; one that mentions only `!x` is. An argument that
  leaves its own open choice owes "a witness for ?x", and a referent
  statement as its own target owes one for each referent, so `label` and
  `evaluate` agree.
- **Holes.** The unfolder numbers the open sites of a debate term `?1`,
  `?2`, ... (presumed: `!1`), which no referent can be.
- **Pipelines.** Debates with referents, open choices or instances need
  `pipeline unfolded.`; the shared route refuses them. A debate that
  reaches a statement in a context without referents is evaluated from
  its unfolded term on either route.

## Render styles

`render TARGET STYLE` supports:

- `argumentation` (the default)
- `dialectical`
- `intuitionistic`
- `vanilla`
- `pruefschema`: a German check list (*Prüfschema*)
- `checklist`: the same check list in English
- `mirror`: the proof term with its contexts mirrored, read right to left
  (`pres/mirror.py`): `λx:A.μα:A.<x||α>` proves `A->A`, its dual
  `<α||x>.A:αμ.A:xλ` refutes `A-A`, and the two terms are mirror images,
  so the direction of reading tells a μ from a μ̃ and a λ from a λ̄. The
  symmetry is one of terms: at the mirrored position a proposition stands
  as its dual (`A->A`, `A-A`). The duality behind it is
  `core/ac/duality.py`, which `tests/test_duality.py` checks against
  Fellowship. Propositional and first-order constructors, and negation
  and co-negation, each the other's dual (`(~A)* = -(A*)`).

The two check-list styles phrase an owed site by its label once the term
is evaluated: `not established:` / `Prüfung fehlgeschlagen:` (OUT),
`undecided:` / `offen:` (UNDEC), `established:` / `es liegt vor:` (IN),
and `to be checked:` / `noch zu prüfen:` before evaluation. The bottom
alternative of a scaffold (the conclusion owed when every argument above
it falls) reads `otherwise not established:` / `andernfalls nicht
erwiesen:`, and a closed check names its outcome (`check completed
(holds)` / `(refuted)`). Their quantifiers and connectives are in the
style's language.

`render ... shared` prints the shared form of a debate instead of its
expansion, which abridges large terms: each sub-debate the debate reaches
more than once is printed once under a header (`Check NAME:` / `Prüfung
NAME:`) with its open sites (`to be shown:`, `presumed:`), and every
occurrence cites it (`see check NAME: ...`). Without a style it prints the
shared term itself.

Examples:

```bash
.venv/bin/acdc --interactive
```

Then inside the REPL:

```text
render myarg vanilla.
render myarg dialectical evaluated.
render myarg checklist evaluated.
render issue :Registrable checklist shared.
```

## Examples

### Arguments, a debate and an evaluation

File: `tests/debates.fspy`: Tweety flies, being a bird (`tweety`, a
presumed rule); it does not, being a penguin (`penguin`, presumed); a photo
shows it is no penguin (`photo`, presumed). Below, the start of the file
and, after it, a debate over its arguments:

```text
lk.
declare Bird, Penguin, Flies, Photo, Sings : bool.
declare bird : (Bird).
declare penguins_dont_fly : (Penguin -> ~Flies).
declare photos_show : (Photo -> ~Penguin).
argument tweety : (Flies).
cut (Bird -> Flies) birds_fly.
by default.
next.
elim.
axiom bird.
moxia birds_fly.
dixi.
...
debate pro closed d : Flies.
tweety.
rebut penguin tweety.
undermine photo penguin.
ct.
evaluate d.
```

`evaluate tweety.` on the document gives a value: penguin attacks the
presumption that birds fly, and photo defeats penguin.
`docs/minicourses/minicourse-api.org`, lesson 4, checks this document with
the debate.

### Counterargument and undercut example

File: `tests/counterarguments_and_undercut.fspy`

This script demonstrates:
- `counterargument ... dixi.`
- debates (`debate ... cedat tempus.`) with `undercut` moves
- `evaluate`
- `label`
- `deny` / `moxia`

Run it with:

```bash
.venv/bin/acdc --script tests/counterarguments_and_undercut.fspy
```

### Support example

File: `tests/basic_support.fspy`

Demonstrates:
- debates with `support` and `undercut` moves
- `render ... vanilla`
- `label`

### Antitheorem / moxia example

File: `tests/moxia_antitheorem.fspy`

```text
declare A : bool.
deny mA : (A).
antitheorem notA : (A).
moxia mA.
qed.
```

## Running tests

```bash
make test
```

Manual alternative:

```bash
source .venv/bin/activate
pytest -q tests
```

The performance tests - size and growth of the debate on generated
documents (doubled chains of up to sixteen levels, the size table of
docs/minicourses/minicourse-sharing.org) - carry the pytest marker `perf`
and are part of the default run; they take about two seconds. Run them on
their own before stating a performance claim.

```bash
make test-perf          # or: pytest -q -m perf tests
```

`make test` runs on the defaults (the kernel); `make test-fellowship` runs
the same tests on the Fellowship route whole (`ACDC_BACKEND=fellowship`),
and `make test-compare` compares the two routes in full: every test, the
slow ones included, with the commands, the reading of the wrapper's syntax
and the type check each done both ways (all three switches on `shadow`); a
difference fails the test (kernel/README.md). `ACDC_BACKEND=shadow` alone
compares the commands only, reading with Lark and replaying the type check. Tests of Fellowship itself are marked `fellowship` and
run on it whatever the backend.

`make test` runs on every core and leaves out the slow tests, listed in
`tests/slow_tests.txt`: the costlier fixture sweeps and most random-document
seeds. Run them with `make test-all` before a commit that touches sharing,
unfolding, evaluation or the solver. `tools/list_slow_tests.py` regenerates the
list from a sequential run's timings. A plain `pytest` runs sequentially, with
the same selection.

## Development commands

```bash
make reset-venv
make cli ARGS="--help"
make test
make test-perf
make lint
make format
make typecheck
make binlink
```

`make binlink` creates a short local `./acdc` symlink to `.venv/bin/acdc`.

## Repository layout

- `kernel/` — the type-checking kernel (Rust crates, its specification,
  plan, divergences from Fellowship, corpus, tools and gate reviews)
- `core/` — the argument calculus (`ac/`), transformations, labelling and
  evaluation (`comp/`), arguments, debates and the debate compiler (`dc/`)
- `pres/` — presentation layers (proof terms, NL)
- `wrap/` — the session, document, syntax, interpreter, service, JSON
  and CLI, and the native Fellowship subtree
- `wrap/fellowship/` — native prover sources and `fsp` binary build target
  (the optional Fellowship route)
- `docs/` — the integration guide for the document UI and the minicourses
- `examples/` — a reference HTTP server over the service layer
- `tools/` — migration scripts for the command syntax
- `bench/` — scaling benchmarks
- `tests/` — pytest tests and `.fspy` / `.fsp` examples
- `pyproject.toml` — package metadata and console-script entry point
- `Makefile` — development and testing shortcuts
- `README.md` — this file

## Notes on Fellowship itself

The native prover bundled here is Fellowship, written by Florent Kirchner and
Claudio Sacerdoti Coen, implementing the
$\bar{\lambda}\mu\tilde{\mu}$-calculus. AIDA's kernel checks the same
calculus; its specification (`kernel/SPEC.org`) was read off Fellowship, and
where it departs from Fellowship's behaviour is listed in
`kernel/DIVERGENCES.org`.

Useful background references:
- Curien and Herbelin on the calculus:
  http://pauillac.inria.fr/~herbelin/publis/icfp-CuHer00-duality+errata.pdf
- Florent Kirchner's thesis:
  https://pastel.hal.science/pastel-00003192v1/document

For raw prover usage, build and run `wrap/fellowship/fsp` directly and use
`help.` inside the prover.

## License

AIDA is distributed under the **GNU General Public License version 3 only**
(`GPL-3.0-only`), except for third-party material that carries its own license.
See the top-level `LICENSE` file for the GPLv3 text.

The bundled Fellowship source under `wrap/fellowship/` was originally written
by Florent Kirchner and Claudio Sacerdoti Coen and is distributed under
**CeCILL v2.0**; its full license text is retained in
`wrap/fellowship/COPYING`. Files derived from that source retain their original
CeCILL notices and identify the AIDA modifications separately. The combined
modified Fellowship work in this repository is distributed under
`GPL-3.0-only`, as permitted by CeCILL v2.0 Article 5.3.4.

The manuscript source under `papers/comma2026/` has its own academic-content
license; see `papers/comma2026/LICENSE.md`. Publisher-supplied templates and
other third-party files retain their respective licenses and notices.
