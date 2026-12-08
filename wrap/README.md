# Wrapper (sessions, syntax, service and CLI)

Files
- prover.py
  - ProverWrapper, the session: its backend (below), its settings and a
    re-entrant lock every send holds. It holds one document at a time
    (`doc`) and `new_document()` replaces it. Its three switches are fixed
    for its life (kernel/PLAN.md 4.4): `backend_mode` (`kernel`, the
    default; `fellowship`; `shadow`), `parser_route` (`kernel`; `lark`;
    `shadow`) and `typecheck_route` (`direct`; `replay`; `shadow`), given to
    `setup_prover()` or by ACDC_BACKEND, ACDC_PARSER, ACDC_TYPECHECK_ROUTE;
    on the `fellowship` and `shadow` backends the parser and the type check
    default to the Fellowship route's (`lark`, `replay`). `settings()` puts
    the session's parser in force around a service call or a command.
  - send_command(): the derived connectives elaborated, the reply's
    warnings, notes and refusals applied, the declarations taken over; the
    logic toggles, valid at the head of a document only.
  - Exceptions: ProverError, MachinePayloadError (defined in backends/base.py).
  - Env: FSP_ECHO_NOTES toggles note logging; ACDC_NO_RENDER=1 stops
    `graph ... show` writing image/DOT files (ACDC_NO_OPEN=1 only stops the
    viewer).
- backends/
  - What executes the session's commands (kernel/PLAN.md, 4.4).
    kernel.py: KernelBackend, the kernel's proof-state engine in process
    (`aida_kernel.Session`, the default), which answers each command with
    Fellowship's machine payload and attaches the term as a tree
    (`proof-term-tree`); ShadowBackend, Fellowship's answers used and the
    kernel's compared (compare.py).
    fellowship.py: FellowshipBackend, one Fellowship process spoken to over
    pipes (pexpect, the extra `fellowship`; `ACDC_TRANSPORT=pty` for a
    terminal), and the reader of its machine payloads, which the kernel
    backend uses too. Env (the Fellowship route only): ACDC_TIMEOUT (seconds
    per command before a warning, default 5), ACDC_GRACE (seconds more,
    default 300); FSP_MACHINE=1 enables machine mode.
  - record.py: the golden-corpus recorder of the kernel rewrite. With
    ACDC_RECORD=DIR every backend writes each proof attempt (environment,
    statement, every command with its state, how it ended) and each refused
    top-level command to DIR/raw/; `make kernel-corpus` builds the corpus
    from them (kernel/tools/).
- sexp_parser.py
  - The S-expression reader for the machine payloads (Fellowship's, and the
    kernel engine's, which prints them alike).
- document.py
  - Document: everything a new document replaces - logic, declarations,
    decorations, names, arguments, the document graph, debates, caches.
    Nothing module-global: two sessions never share one.
- prefix.py
  - Debate-local names `DEBATE__name`: everything a `register debate`
    block declares is local, sorts included (what is shared is declared
    before the block); renaming in declarations, a term's leaves, the
    propositions on its nodes and first-order terms; the prefix the
    owning document reserves (`ProverWrapper.reserve_prefix`); and how a
    debate shows its own names (`display_names`, `shown`).
- debate_session.py
  - DebateSession: a debate's own session (`ProverWrapper.spawn_child`,
    classical, the owner's settings) holding the declarations a debate needs
    and its arguments, made from a DebateSpec on first use - its
    declarations, arguments and the debate it holds, with its moves - so a
    restart or an extension makes all of it again; on the kernel it starts
    from the environment derived from the owner's (`Env.derive`, no
    declaration replayed), on Fellowship it is a second process that
    replays the declarations;
    `scope_spec` builds the spec for arguments of the owning document. A new
    document, or closing the owner, closes it.
- registry.py
  - The argument discipline at `dixi` (`enforce_discipline`,
    `DisciplineRefused`; the checks are core/dc/discipline.py), and
    statements, refinement and citation: the wrapper's registry of every
    statement and argument; the engine keeps the strict proofs only. On the
    kernel an argument being recorded holds its proof state in a private
    engine session, and `dixi` checks it with no step replayed.
- syntax.py
  - The one command syntax of scripts, the REPL and document checks:
    split() cuts a text into units with their spans, parse() reads one
    command. Every command ends in "."; what contains dots is double-quoted.
    Fellowship's own commands (the engine's command language) are opaque
    and pass through. Earlier forms are
    refused with their replacement.
- interpreter.py
  - Interpreter: runs parsed commands against a session - argument and
    debate blocks, statements, queries - and returns one Outcome per
    command (status, message, result, span).
- service.py
  - Service: the session's operations as calls that return result objects
    and raise AidaError (code, stage, diagnostics); the CLI is a printer over
    it. Every call holds the session lock and collects its own warnings.
    Service.check(text) replays a whole document and reports on every
    command; Service.import_document() imports from another formalism.
- serialize.py, schemas/aida.schema.json
  - Versioned JSON for every result, error and report (`{"aida": "2.0",
    "kind": ...}`), terms as text and as trees; the JSON Schema describes it.
- importers.py
  - The importer contract and the `acdc.importers` entry point (s(CASP):
    the scasp-aida package); `acdc.importer_sources` for an importer that
    reads its language's own files (`register debate ... import`).
- cli.py
  - The CLI: setup_prover(), execute_script(), interactive_mode(), and the
    printers over the service (graph, label, evaluate, explain, render,
    debates, ...).

Notes
- Programs use the service (`docs/dui-integration.md`,
  `docs/minicourses/minicourse-api.org`); `examples/http_adapter.py` is a
  reference HTTP server over it.
- Keep logging configuration in CLI helpers configurable (FSP_LOGLEVEL supports TRACE).
- The TRACE level itself lives in core/logging_util.py, not here: core modules
  log at TRACE without importing the CLI. cli.py re-exports it.
- The pipeline narrates itself at DEBUG (see the top-level README); `explain ARG`
  captures that account for one evaluation and prints it grouped by stage.
