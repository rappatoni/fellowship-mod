# Integrating AIDA into the document UI

For the document UI (branch `DUI`): how a server uses AIDA, what it gets
back, and what to watch for. The HTTP server, its endpoints and the editor
are the UI side's; AIDA provides the service layer, the JSON formats and
this guide. `examples/http_adapter.py` is a runnable reference server
(standard library only) that does everything below; take from it what is
useful.

## What changed since the `DUI` branch was cut

The branch predates three changes that break `server.py` and `prototype.py`:

- **`core.comp.color` is gone.** Statuses come from the debate pipeline:
  a verdict per issue (`value`, `open`, `exception`) and a label per
  statement (`IN`, `OUT`, `UNDEC`), under a mode (`skeptical` /
  `credulous`) and a semantics (`grounded`, `complete`, `preferred`,
  `stable`).
- **The grafting verbs are gone** (`Argument.attack`, `.support`,
  `.undercut`, ...). Every registered argument joins the *document graph*,
  where conflicts arise by proposition identity; a *debate* names an
  ordered selection of arguments (README, *Debates*).
- **The syntax changed** (README, *Command syntax*): every command ends in
  `.`; arguments are `argument N : (P).` ... `dixi.` (or `cr.`); debates
  end with `cedat tempus.` (or `ct.`); proof terms, templates and file
  names are double-quoted. `tools/migrate_syntax.py` rewrites old files.
  The editor's own block syntax is no longer needed: send the document
  text as it is.

## Installing

From the repository root (`make install`; the README has details):

- the Python environment: `make install` (or `uv` into `.venv`), which
  builds the kernel's module `aida_kernel` (Rust; `make kernel`); `make
  install-kernel` installs the kernel alone, without Fellowship, `pexpect`
  and `lark`;
- Fellowship, optional (the Fellowship route, `backend="fellowship"`, and
  the background audit): `make fsp` builds `wrap/fellowship/fsp` (OCaml);
  `ACDC_FSP` points elsewhere;
- the labeller's two ADF solvers, both built by `make install` (Rust):
  adf-bdd (`make adf-bdd`; `ADF_BDD_BIN` points elsewhere) and BAss, for
  stable (`make bass`; `BASS_BIN`). Without adf-bdd there are no labels and
  no evaluations; graphs still work. Without BAss, stable labellings come
  from adf-bdd, with a warning in `diagnostics`.

Under WSL build both natively inside WSL; the server then runs there too.

## Sessions

A *session* is one proof-state engine with its settings
(`wrap/prover.py`, `ProverWrapper`; `wrap.cli.setup_prover()` makes one). It
holds one *document* at a time (`wrap/document.py`). Sessions in one process
share nothing. By default a session runs on AIDA's kernel, in process: it
owns no operating-system process. `setup_prover(backend="fellowship")`
makes a session on the Fellowship route instead, with a Fellowship process
of its own (it needs `fsp` and the extra `fellowship`); the two kinds can
run side by side. The parser and the type-check route are settings of the
session too (`parser=`, `typecheck_route=`; README, *The kernel and the
Fellowship route*).

```python
from wrap.cli import setup_prover
from wrap.service import Service

session = setup_prover()           # a session on the kernel
svc = Service.of(session)          # the session's operations
...
session.close()                    # always: on Fellowship it ends the process
```

**Concurrency.** Every service call holds its session's lock, so calls on
one session are serialised and calls on different sessions run in
parallel. The kernel's calls release the interpreter while they run; the
debate pipeline itself is pure Python and contends for the GIL, so heavy
concurrent use wants worker processes; sessions live in memory, so route a
client to the same worker every time (sticky sessions). Bound the number of
sessions and close idle ones; on the Fellowship route each holds a process
and its pipes.

**Transport (the Fellowship route).** AIDA talks to Fellowship over pipes:
commands of any length work. A command slower than `ACDC_TIMEOUT` seconds (default 5) is waited
for `ACDC_GRACE` seconds more (default 300) with a warning; if it still
does not answer, the prover is stopped and the session refuses every later
call. A solver gets `ADF_BDD_TIMEOUT` seconds (default 120) per labelling.

## Checking a document

The editor's main call. Send the whole text; AIDA replays it in a new
document of the session and reports on every command:

```python
report = svc.check(text)
```

`to_json(report, session)` (`wrap/serialize.py`) gives:

```json
{"aida": "2.0", "kind": "report", "ok": false, "seconds": 0.09,
 "entries": [
   {"span": {"line": 44, "col": 1, "end_line": 44, "end_col": 24},
    "text": "rebut photo penguin", "command": "move", "status": "refused",
    "message": "debate 'd': rebut: 'photo' concludes Penguin:, but ...",
    "error": {"code": "content", "stage": "debate", ...}, "result": null,
    "diagnostics": []},
   {"span": {...}, "text": "evaluate d", "command": "evaluate", "status": "ok",
    "result": {"kind": "evaluation", "verdict": "open", "sigma": [...], ...}}
 ]}
```

A `dixi` entry can be refused with `"stage": "record"` when the recorded
term is not an argument of the pure level (README, *Recording commands*):
the message names the argument and the continuation or hypothesis used
twice, or the pure command that is a debate scaffold. The editor should
show it at the block's span; nothing was registered.

- `status` is `ok`, `refused` (the document refused it: underline it),
  `reported` (a query the pipeline refused: show the message), `error`
  (Fellowship refused it), `fatal` (the connection broke), `skipped`
  (a CLI-only command such as `explain`), `comment` or `stop`.
- Queries written in the text (`evaluate d.`, `label d.`, `graph d.`) carry
  their result at their own line: that is how to show "the state of the
  debate at line N".
- The check goes on after a problem, so one pass shows every problem. It
  costs a replay of the whole text each time; measured at about 0.1 s for
  a 50-command document.

## Queries

After a check, the session holds the document; queries work on it:

| Call | Result kind | Holds |
|---|---|---|
| `svc.graph(target, whole=False, labels=True)` | `graph` | nodes (statements, with grounded labels), hyperedges, default markers |
| `svc.label(target, semantics)` | `labellings` | every labelling of the semantics |
| `svc.evaluate(target, mode=, semantics=, base=, witness=, favour=)` | `evaluation` | `verdict`, `sigma` (the witness labelling), the normal form, the graph; `semantics` is the one used: left out (None) it is stable, or grounded with a warning where no stable labelling exists (until 2026-12-08 the default was preferred) |
| `svc.term(target, which)` | `term` | a term: `unfolded` (the default), `registered`, `evaluated` |
| `svc.render(target, which, style)` | `rendering` | natural language (`argumentation`, `dialectical`, `vanilla`, `pruefschema`, ...) of the same terms, or `shared` |
| `svc.inventory()` | `inventory` | declarations, arguments (with their spans), debates, names |

A target is a name (an argument or a debate), `issue :X` (X proved) or
`issue X:` (X refuted); `svc.target(text)` reads one.

**Linking back to the text.** Every edge of a graph names the argument it
came from (`argument`) and that argument's `span` in the checked text; the
inventory gives each argument's span too. An argument's exposed nodes
(its lemmas and lambdas, `NAME.μ1`, `NAME.λ1`) are edges of their own
and carry the argument's span: there is no finer provenance yet. A
declared axiom an argument applies is an edge named after the axiom,
shared by every argument that applies it; its `argument` is the axiom's
name and its `span` is null. A *statement* is `{prop, side,
key}`; `key` is a stable id across checks of the same document.

**What to colour with.** The editor decides; the material is: the verdict
of an issue or debate, the label of every statement (`sigma` of an
evaluation, or the grounded labels of a graph), and the mode and semantics
they hold under. AIDA keeps its own words; the colours are the editor's.

## Terms

A term is `{"pres": "...", "tree": {...}}`: the printed term and its tree,
every node `{"id", "node", ...}` (`binder`, `term`, `context` for children;
`prop`, `name`, `number` and the like as text; `label` where the term is
labelled). `wrap.serialize.term_from_tree` reads a tree back exactly.

## Errors

A refusal raises an `AidaError`; `to_json(error)` is
`{"kind": "error", "code", "stage", "message", "span", "cause",
"diagnostics"}`. Codes: `not_found`, `invalid`, `refused`, `logic`,
`unfold`, `typecheck`, `compile`, `evaluation`, `recursion`,
`adf_bdd_missing`, `adf_bdd_timeout` (since 1.3: a solver, adf-bdd or
BAss, found no labellings within `ADF_BDD_TIMEOUT` seconds, default 120;
the message names it), `content`.
`diagnostics` holds the warnings AIDA logged
during the call (on results too). One of them is stable to match on: an
alarm of the background audit (an independent re-check disagreed with a
labelling AIDA gave; README.md, "The background audit") has the logger
`wrap.audit` and a message beginning `audit_alarm:`; each alarm appears
once per process. The reference adapter answers 404 for
`not_found`, 422 for any other refusal.

## Hammers

`svc.hammer(issue, reasoner="aspic", presumables=[...])` lets an external
reasoner construct arguments for `issue` and its contrary from the
document's declarations (wrap/hammers.py; the `tweety-aida` package
provides `aspic`) and registers them and their debates in the current
document. The result, `HammerReport`, names the arguments and debates
registered and carries the hammer's notes and every refused registration
or move; `to_json` gives `{"kind": "hammer", "issue", "reasoner",
"arguments", "debates", "notes", "text", "diagnostics"}`. An unknown
reasoner is `not_found`, an issue the hammer cannot use `invalid`.

## Importing from s(CASP)

With the `scasp-aida` package installed (it registers itself as an
importer), `svc.import_document("scasp", json_data, name="imported")`
translates s(CASP) JSON, checks the resulting document, and returns its
text, the check, and the *provenance*: every block's span with the
justification node it came from (a JSON pointer into the s(CASP) output),
and every binder of the imported term with its node. Errors and labels can
then be shown against the s(CASP) source.

A debate can also be registered by its term, its own declarations local to
it: `svc.register_debate(name, issue, term, declarations, legacy=False)`
(the `register debate` block of the README). It lives in a session of its
own; `graph`, `label`, `evaluate` and `term` on its name
answer from the term it was given, and `svc.display_names(name)` gives how
it shows its own `NAME__x` names.
`svc.import_debate(name, language, source)` (or `data=` for the importer's
input already read) registers one an importer writes into the current
document - unlike `import_document`, which starts a new document - and
keeps its provenance on the debate: `debate.provenance["arguments"]` maps
each extracted argument's binders to the importer's source nodes.

## JSON formats

Every object is a versioned envelope `{"aida": "2.0", "kind": ...}`,
described by `wrap/schemas/aida.schema.json` (JSON Schema 2020-12). The
version follows semver: additions raise the minor version, changes the
major one.

- 2.0 (2026-12-05): an argument's term is by default the debate term
  unfolded for it in the current document (aida-unfolded-default):
  `term` and `render` without `which` give `unfolded`, and `registered`
  is the argument as registered, a term (it was the text Fellowship
  returned). Removed: the `tree` result and `svc.tree` (the acceptance-tree
  renderer), and the terms `enriched` (now `registered`) and `normal` (the
  legacy reducer's normal form; `evaluated` is the normal form of the last
  evaluation).
- 1.3 (2026-11-27): the error code `adf_bdd_timeout` (a labeller timeout
  was a raw exception before); the `hammer` result.
- 1.2 (2026-10-30): registered debates (aida-registered-debates). A
  `debate` result - for `register_debate`, `import_debate`,
  `start_extension` and the close of an extension - carries the debate
  (`$defs/debate`); the inventory's debates are described by the same
  definition and gain `kind` (`recipe`, `registered`, `extension`),
  `parent`, `arguments`, `refused`, `roundtrip` and `source`.
- 1.1 (2026-10-20): a `graph` result names the labelling its labels are,
  `labelling` (a string, or null without labels): `"grounded
  labelling"`, or the semantics and mode asked for and how the labelling
  was chosen (`Service.graph(..., semantics=, mode=)`; `graph ... preferred
  credulous` in the CLI).
- 1.0: the first version.

## Known limits

- First-order debates and debates in `lj` or minimal logic are refused
  (`code: "logic"` or a compile refusal); the document is otherwise
  checked.
- Attack and support points are an argument's sites, its conclusion and
  its exposed nodes (the axioms it applies, its lemmas, its lambdas;
  move targets of kind `derivation`, reached by `attack` and `support`).
  An intermediate conclusion on the spine of a curried application is
  none, by decision. Exposed nodes carry their argument's span only.
- `explain` (the forensic account of an evaluation) is CLI-only.
