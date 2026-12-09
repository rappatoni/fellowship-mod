# Plan: replace Fellowship with a purpose-built type-checking kernel

AI-written plan (Claude Fable 5.2, 2026-12-06). Implementation by Opus 5.5; reviews at the
gates of §9 by Fable. First step of the implementation copies this file to `kernel/PLAN.md`
in the new worktree so that every later session and review refers to the same text.

## 1. Context

AIDA's wrapper uses Fellowship as its prover. What I found in the code:

- **Fellowship has no type checker for proof terms.** A proof is validated only while
  tactics run (`wrap/fellowship/tactics.ml`); `qed` checks that no goal is left and
  nothing else. AIDA's "type check" (`core/dc/typecheck.py`) therefore turns a term back
  into tactics (`core/ac/instructions.py`), replays them in a throwaway theorem, parses
  the term Fellowship prints, and compares shapes. Fellowship's own `TODO` lists "a
  type-checker for proof terms" as future work.
- **The cost is in that detour**, measured in `bench/perf-2026-11/REPORT.org`: N+4 round
  trips per check, a whole-term rebuild per tactic step, a bytecode build, a full text
  snapshot, and a Lark Earley parse of the reply (about 70 % of a 1,822-node check). A
  45,000-node term takes 331 s; with three prototyped fixes 57 s, of which 32 s is the
  Python parse-back.
- **State is split.** Signature, proved statements and the open proof live in Fellowship's
  global mutable state; names, arguments, debates and the graph live in the wrapper; they
  are kept in step by replaying (`discard theorem.` on every failure path, a second
  Fellowship process per registered debate, a full replay of a recording at `dixi`).
- Rendering, natural language, derived connectives, citation, unfolding, sharing,
  evaluation and labelling are already wrapper code. Fellowship is still used for: the
  primitive proof steps of user-written proofs, printing terms and goals, the declaration
  table, the store of strict theorems, and the logic switches.

Intended outcome: a new kernel that checks proof terms directly, fast, in the wrapper's
process; the document model wholly in the wrapper; Fellowship kept only as the reference
during implementation and, afterwards, as one of three independent checks that a
background audit runs on randomly chosen proof terms (Fellowship, Rocq, an automated
prover). The kernel stays "untrusted" in that sense.

`tasks.org` already asks for this in outline (`aida-certificate-checking-architecture`,
tasks.org:11879); this plan realises it.

### Terms used in this plan

- **statement**: a proposition with a side (to be proved, or to be refuted).
- **open site**: a place in a term where a proof or refutation is missing: an
  *obligation* (`?n`, owed) or a *delegation* (`!n`, handed to the other side).
- **certificate**: a self-contained text file with the declarations in force, one
  statement, one proof term, and (in test files) the expected verdict. It is what the
  kernel's command-line checker reads, what the corpus consists of, and what the audit
  hands to the other checkers.
- **checker**: the part of the kernel that decides whether a term proves or refutes a
  statement. Nothing else in the kernel can make a wrong term pass.
- **reader**: the part that parses text and fills in what a written term leaves out (for
  example the formula of a cut) before the checker sees it. Lean calls this elaboration.
- **proof-state engine**: the part that holds a proof under construction and carries out
  the primitive steps (`cut`, `elim`, `axiom`, `moxia`, `by default`, `next`).
- **shadow run**: both Fellowship and the new kernel execute the same request and the
  results are compared; Fellowship's result is the one used.
- **gate**: a point where implementation stops until a review by Fable is recorded.

## 2. Decisions

Decided by the author on 2026-12-06:

1. Work happens on its own branch in its own worktree:
   `git worktree add ../fellowship-mod-kernel -b kernel-rewrite main`, with its own
   `.venv` and its own Fellowship build, as the IRIS worktree has. Nothing is merged or
   pushed without the author's approval.
2. The primitive proof steps are implemented in Rust, in the same library as the checker
   but outside it. Every finished term is checked again by the checker.
3. The kernel is loaded into Python as an extension module; the same library also builds
   a command-line checker.
4. The reference Fellowship may be patched minimally for the Rocq export (batch file
   output; refutations and open sites exportable). Its proof-checking code stays frozen.
   This plan gets refutations and open sites exported by rewriting the term in the
   audit's driver before export (§7), so the OCaml patch is the batch output plus
   whatever fixes the export trial of M0 shows to be necessary.
5. Version 1 accepts and rejects exactly what Fellowship does. Behaviour that looks
   accidental is copied and entered in a list of differences for the author's later
   decision (`kernel/DIVERGENCES.org`).

Recommended by this plan (approved with the plan):

6. **Language: Rust.** No garbage collector pauses, cheap interning and arenas, PyO3
   gives the in-process binding, `cargo` is already a build requirement (adf-bdd), and
   the tooling for the verification strategy exists (proptest, cargo-fuzz, cargo-mutants,
   criterion). OCaml would allow reusing Fellowship's code, which is what we want to
   leave behind, and its Python binding is weaker.
7. **Document model: entirely in the wrapper.** The kernel has no current document, no
   global state, no history. It offers immutable values: an *environment* (signature,
   declared and proved statements, denied and refuted statements, logic) and a *proof
   state*. The wrapper's `Document` holds the environment; a recording holds its proof
   state. Extending an environment with a theorem is possible only through a successful
   check. See §4.
8. **Automated prover for the third check: Vampire** (5.0.1, `brew install vampire`). It
   reads many-sorted first-order problems (TPTP TFF), is the strongest general
   first-order prover, and can report a counter-model (`CounterSatisfiable`), which turns
   a kernel bug into positive evidence instead of a time-out.
9. Conjunction and disjunction: propositions only (they can be declared, as today); no
   proof-term constructors, as in AIDA's fragment. `~A` and `-A` are read by the kernel
   and replaced by `A -> false` and `true - A` on the way in, so two spellings of one
   statement are one statement for the kernel.
10. Not ported: `focus`, `elim in`, `contraction`, `weaken`, the `;` tacticals (the last
    crash the current Fellowship), `undo`, `help`, `checkout`, `export`. M0 verifies that
    no script or test uses them; each is refused with a message and listed as a
    difference.

## 3. Lessons from the literature on implementing checkers

Implementation techniques only; the calculus is AIDA's own (SPEC, §5).

| Source | Lesson | Where it is applied |
|---|---|---|
| Lean 4 kernel; Lean4Lean (Carneiro, [arXiv 2403.14064](https://arxiv.org/abs/2403.14064)); [Type Checking in Lean 4](https://ammkrn.github.io/type_checking_in_lean4/print.html); Rocq's kernel/tactics split ([manual](https://rocq-prover.org/doc/v9.3/refman/language/core/index.html)) | Keep the part that decides acceptance small and explicit; inference, name resolution and tactics sit outside it and their output is re-checked (the de Bruijn criterion). | Checker / reader / proof-state engine as separate crates, §4.1 |
| Lean 4 `Environment` and `addDecl`; Isabelle/PIDE (Wenzel, [arXiv 1905.01735](https://arxiv.org/pdf/1905.01735)); [coq-lsp / Flèche](https://github.com/ejgallego/coq-lsp/) | The kernel is a function on immutable environment values; the document, its versions and incremental re-checking live in a layer above. | Decision 7; environments and proof states as values, §4.2 |
| Lean external checkers: [nanoda_lib](https://github.com/ammkrn/nanoda_lib) (Rust), Lean4Lean, the [Lean Kernel Arena](https://arena.lean-lang.org/) (accept *and* reject tests); `rocqchk` | An exchange format plus independent re-checkers find kernel bugs; reject tests matter as much as accept tests. Lean4Lean found a soundness bug in the C++ kernel. | Certificates, the golden corpus with rejections, the audit, §6–7 |
| Lean `Expr` cached data (hash, flags), nanoda's arenas, [nanobruijn](https://arena.lean-lang.org/checker/nanobruijn/) | Intern terms; cache per-node facts (hash, free names) so equality is one comparison and substitution skips subterms it cannot affect. | Proposition store, §8 |
| Metamath Zero (Carneiro, [arXiv 1910.10703](https://arxiv.org/abs/1910.10703)) | Design the proof format so that checking is essentially linear and needs no search. | Explicit terms for the checker; every rule constant-time on interned data, §8 |
| Kontroli (Färber, [arXiv 2102.08766](https://arxiv.org/pdf/2102.08766v1.pdf)) | A small Rust re-implementation of an existing kernel, validated against the original on its corpora, was faster on all of them; parallel checking is possible if the store allows it. | Method of this plan; parallel checking left as a later option |
| Carcara (TACAS 2023, [doi](https://link.springer.com/chapter/10.1007/978-3-031-30823-9_19)) | A checker with an *elaborator* that makes implicit steps explicit, and holes reported instead of hidden. | Reader outputs a fully explicit term; open sites are reported with their sequents |
| Lean ≥ 4.19 parallel/asynchronous elaboration of theorem bodies ([release notes](https://lean-lang.org/doc/reference/stable/releases/v4.19.0/)) | Checks that are not needed for the next step can run asynchronously. | The audit never blocks the session, §7 |
| Rocq's [critical-bugs list](https://sources.debian.org/src/coq-doc/8.20.0-2/dev/doc/critical-bugs.md); Fellowship's own capture bug (tasks.org:3165) | Kernel bugs cluster in substitution, binding and the more complex features. | No feature beyond the fragment; an adversarial suite for capture and fresh-variable conditions, §6.5 |
| smalltt (Kovács, [repo](https://github.com/AndrasKovacs/smalltt)); Hashing modulo alpha-equivalence (Maziarz et al., PLDI 2021, [arXiv 2105.02856](https://arxiv.org/pdf/2105.02856)) | Naive substitution and blanket hash-consing both have costs; measure. Equality up to renaming of bound variables can be a cached canonical identity. | Substitution only at quantifier steps, memoised; a cached renaming-invariant identity per proposition, §8 |
| Grokking the Sequent Calculus (Binder et al., ICFP 2024, [arXiv 2406.14719](https://arxiv.org/pdf/2406.14719)); Curien and Herbelin 2000; Kirchner's thesis | Reference presentations of the λ̄μμ̃ term language and its typing as two judgements plus commands. | Shape of the checker (three mutually recursive functions), SPEC |
| [Vampire](https://github.com/vprover/vampire) releases; TPTP TFF | Many-sorted problems are supported natively; Homebrew has a [formula](https://formulae.brew.sh/formula/vampire). | Third check, §7 |

From memory, not re-read for this plan: de Moura and Ullrich, "The Lean 4 Theorem Prover
and Programming Language" (CADE 2021); Barendregt and Wiedijk, "The challenge of computer
mathematics" (the de Bruijn criterion); Pollack, "How to believe a machine-checked
proof"; Filliâtre and Conchon, "Type-safe modular hash-consing"; Dunfield and
Krishnaswami's survey of bidirectional typing. Opus should consult current PyO3 and
maturin documentation rather than rely on memory for API names.

## 4. Target architecture

### 4.1 Layers of the kernel (`kernel/`, a Cargo workspace)

Dependencies point downward only.

| Crate | Role | Constraints |
|---|---|---|
| `aida-kernel` | **The checker.** Interned names, sorts, first-order terms, propositions; explicit proof terms (every cut carries its formula, every `λ`/`*`/pair is resolved as propositional or first-order, every site carries its statement); `Env`; `check(env, judgement) -> Result<Vec<OpenSite>, CheckError>`. | No parsing, no I/O, no Python. `#![forbid(unsafe_code)]`; clippy denies `unwrap_used`, `expect_used`, `panic`, `indexing_slicing`. No dependency beyond `std` and a hasher. Target size ≤ 1,500 lines. |
| `aida-elab` | **The reader.** Lexer and parser for propositions, sorts, first-order terms and proof terms (the grammar of `core/ac/syntax.py:39-166`) and for Fellowship's command language (`parser.mly`); printer with Fellowship's conventions; resolution of the `λ`/`*` ambiguities from the environment (what `core/ac/resolve.py` does); `~A`, `-A` replaced by their definitions (`core/ac/derived.py`); inference of cut formulas; sorts of discourse referents (`core.ml:464-556`); peeling of the root wrapper (`instructions.py:36-45`). | Its output is always passed to the checker. |
| `aida-proofstate` | **The proof-state engine.** Immutable proof states (term with open sites, ordered goals, focus); the steps `axiom`, `moxia`, `cut`, `elim` (all forms), `by default`, `idtac`, `next`, `prev`; `qed`, which runs the checker on the finished term. A command layer for `declare`, `deny`, `theorem`, `antitheorem`, `qed`, `discard`, the logic switches. | Copies Fellowship's goal order, goal numbers (`1.1.2`), fresh names (`H1`, …) and messages by code. |
| `aida-cert` | Certificate reader/writer; TPTP writer. | |
| `aida-kernel-py` | PyO3 module `aida_kernel`, built with maturin. | Releases the interpreter lock during work; converts panics to exceptions; deep terms handled with `stacker` (no stack overflow on a 50,000-node chain). |
| `aida-kernel-cli` | `aida-kernel check FILE.cert`, `parse`, `print`, `tptp`, `gen` (test generators), `bench`. | Used by tests, benchmarks and the audit. |

Also in `kernel/`: `PLAN.md`, `SPEC.org` (the calculus as checked, error codes, formats;
marked AI-written), `DIVERGENCES.org`, `reviews/`, `corpus/`, `tests/`, `fuzz/`.

Licence: the new kernel is new code under GPL-3.0-only, written from `SPEC.org`. Opus
must not transliterate Fellowship's OCaml source; where behaviour is copied, it is copied
from the specification and the tests.

### 4.2 Division of labour

**Kernel**: decides well-formedness of declarations and correctness of terms; carries out
primitive steps; reads and prints the concrete syntax; reports open sites with their
sequents; reports errors as codes with data and a position in the term.

**Wrapper**: everything else, and all state. The document (names registry, arguments,
debates, graph, caches, decorations, the user's spelling), sessions, the logic head of a
document, derived tactics and `cite`, unfolding, sharing, strictness, evaluation,
labelling, rendering of goals and messages as text, importers, the service, the audit.

What changes in the wrapper's model:

- `Document` gains `env` (an `aida_kernel.Env`). `doc.declarations` becomes a view
  derived from it; `_update_declarations_from_state` and the declaration snapshot
  re-parse disappear.
- A recording holds a proof state value. Abandoning it is dropping the value: no
  `discard theorem.`, no clean-up paths, no second replay at `dixi`.
- A registered debate's session (`wrap/debate_session.py`) holds an environment derived
  from its parent's instead of a second Fellowship process.
- `Service.check(text)` can keep the environment after each command, so a later
  incremental re-check (`aida-incremental-compilation`) has what it needs. Not built in
  this plan.

### 4.3 Python interface (sketch; SPEC fixes the details)

```python
import aida_kernel as ak
k   = ak.Kernel()                              # one per session; owns the proposition store
env = k.env(logic="lk", minimal=False)         # immutable
env = env.declare(["N"], "type")               # new Env, or ak.KernelError(code, data, where)
env = env.declare_axiom("ax", "forall n:N, P [n]");  env = env.deny("m", "A")
r   = env.check(term, statement="P [O]", side="proof", referents="?x:Pub")
r.sites        # (Site(number, kind, side, statement, hyps, ccls, variables), ...)
r.term         # the explicit term, built only when asked for
env = env.add_theorem("name", statement, side, term)   # closed, no referents, checked
ps  = env.open("name", statement, side, referents)     # ProofState, immutable
ps  = ps.step("cut (A -> B) x")                # new ProofState, or ak.StepRefused(code, ...)
ps.goals; ps.focus; ps.term(); env = ps.qed()
ak.parse_prop(s); ak.parse_term(s, env); ak.print_term(tree); env.certificate(...)
```

Terms cross the boundary as nested tuples tagged with the names of the classes in
`core/ac/ast.py` (one pass each way in Python, `core/ac/kernel_tree.py`), or as text.
Propositions cross as text and are interned by the kernel (a string cache makes repeated
propositions free; the report counted 1,104 parses of mostly repeated propositions in one
check).

### 4.4 Migration seam

`ProverWrapper` (`wrap/prover.py`) is split into the session (kept) and a *backend* that
executes commands: `FellowshipBackend` (today's pexpect code, moved) and `KernelBackend`
(in-process). Both return the state dictionary today's code reads (`mode`,
`current-goal-index`, `goals`, `proof-term`, `decls`, `errors`, `warnings`, `notes`,
`_ui`); `KernelBackend` adds `proof-term-tree` so `Argument._parse_proof_state` need not
parse text. Two switches:

- `ACDC_BACKEND=fellowship|kernel|shadow` — who executes commands.
- `ACDC_TYPECHECK_ROUTE=replay|direct|shadow` — whether a type check replays
  instructions or calls `env.check`.

Both are also options of the command (`acdc --backend fellowship|kernel|shadow`,
`--typecheck-route replay|direct|shadow`; the option wins over the environment variable)
and parameters of a session created through the service. The backend is fixed per
session: the two keep the declarations in different places, so it cannot change inside a
document. **The Fellowship route stays available after cut-over** (§9, M9): it is
today's behaviour unchanged, including the steps of decision 10, and needs `fsp` built
and the optional extra with `pexpect` and `lark`; without them the option refuses with a
message naming what to install.

With these the existing suite (4,316 tests at the last recorded full run, 339 `.fspy`
scripts) is the differential test: it must pass under `kernel`, and under `shadow` every
command's two results are compared and any mismatch is written to
`kernel/shadow-mismatches.jsonl` and fails the test.

Text for people (`_ui`, the goal display, message wording) is produced by the wrapper
from structured state (`wrap/goal_display.py`, `wrap/messages.py`: code → Fellowship's
wording, verbatim where tests or the REPL rely on it).

## 5. The calculus the checker implements (seed of `kernel/SPEC.org`)

Read off `tactics.ml`, `core.ml`, `instructions.ml` and the replay path. Opus completes
it in M1 with a line reference per rule; Fable audits it at G1.

**Data.** Sorts: `type`, `bool`, a name, `S -> T`. First-order terms: a name, or an
application (curried). Propositions: `true`, `false`, a name, application to a
first-order term, `A -> B`, `A - B`, `A /\ B`, `A \/ B`, `forall x,..,y:S, A`,
`exists x,..,y:S, A` (a quantifier node binds a list of names, as in Fellowship). No
equality. An environment Σ has `sign` (name → sort), `thms` (name → proposition: declared
axioms and proved theorems), `mox` (name → proposition: denials and refuted statements),
and the logic (`lk` or `lj`; `minimal` or not).

**Judgements.** With hypotheses Γ, conclusions Δ (both name → proposition, ordered) and
first-order variables Ξ (name → sort, including the theorem's discourse referents):

- `Γ ⊢ t : A | Δ` — the term `t` proves `A`;
- `Γ | e : A ⊢ Δ` — the context `e` refutes `A`;
- a command `⟨t ‖ e⟩` needs a cut formula `P` of sort `bool` (under `sign` and Ξ) with
  `t` proving `P` and `e` refuting `P`.

**Conventions.** `Δ↓` is Δ in `lk` and the empty list in `lj`. A binder named `_` is not
added to Γ or Δ and cannot be referred to. `fresh(x)`: `x` is `_`, or `x` names no
hypothesis, no conclusion, nothing in `sign`, nothing in Ξ (names in `thms` and `mox` are
*not* checked: a hypothesis may shadow a theorem). `==` is Fellowship's identity of
propositions (same abstract syntax, bound names included). `≡` is equality up to renaming
of bound variables; it is what the replay's shape comparison applies to annotations.
`A[n:=u]` is Fellowship's substitution with its renaming of captured binders
(`core.ml:317-353`, mirrored by `core/ac/prop.py` `PQuant.subst`), names chosen
identically.

| Term `t` against `A` | Conditions and premises |
|---|---|
| `x` | `Γ(x)` if `x` is a hypothesis, else `thms(x)`; it must `==` `A` |
| `μx:A'.⟨t‖e⟩` | `A' ≡ A`; `fresh(x)`; `t` proves `P` under Γ with conclusions `[]` in `lj`, `Δ,x:A` in `lk`; `e` refutes `P` under Γ with `Δ,x:A` (in both logics) |
| `λx:A'.t` | `A = A₁ -> A₂`; `A' ≡ A₁`; `fresh(x)`; `t` proves `A₂` under `Γ,x:A₁`, Δ |
| `e*t` | `A = A₁ - A₂`; `e` refutes `A₂` under Γ, Δ; `t` proves `A₁` under Γ, Δ |
| `λx:S'.t` (first-order) | `A = forall n,ns:S, B`; `S' = S`; `fresh(x)`; `t` proves `forall ns:S, B[n:=x]` (just `B[n:=x]` if `ns` is empty), with `x:S` added to Ξ |
| `(u,t)` | `A = exists n,ns:S, B`; `u` has sort `S`; `t` proves `exists ns:S, B[n:=u]` |
| `_T_` | `A = true` |
| `?k`, `!k` (optionally `:A'`) | any `A` (`A' ≡ A` if given); recorded as an open site: obligation or delegation, with Γ, Δ, Ξ |

| Context `e` against `A` | Conditions and premises |
|---|---|
| `α` | `Δ(α)` if `α` is a conclusion, else `mox(α)`; it must `==` `A` |
| `μ'x:A'.⟨t‖e⟩` | `A' ≡ A`; `fresh(x)`; `t` proves `P` under `Γ,x:A` with conclusions `Δ↓`; `e` refutes `P` under `Γ,x:A`, Δ |
| `t*e` | `A = A₁ -> A₂`; `t` proves `A₁` under Γ, `Δ↓`; `e` refutes `A₂` under Γ, Δ |
| `λx:A'.e` | `A = A₁ - A₂`; `A' ≡ A₂`; `fresh(x)`; `e` refutes `A₁` under Γ with conclusions `Δ↓,x:A₂` |
| `u*e` (first-order) | `A = forall n,ns:S, B`; `u` has sort `S`; `e` refutes `forall ns:S, B[n:=u]` |
| `(x:S').e` | `A = exists n,ns:S, B`; `S' = S`; `fresh(x)`; `e` refutes `exists ns:S, B[n:=x]`, with `x:S` added to Ξ |
| `_F_` | `A = false`; refused in minimal logic |
| `k?`, `k!` | as for term sites |

**Top level.** A theorem of `P` with referent environment R: `P` has sort `bool` under
`sign` and R; the body proves `P` with Γ and Δ empty and Ξ = R. An antitheorem: the body
refutes `P`, likewise. A root wrapper `μx:P.⟨t‖x⟩` with `x` not free in `t` (dually
`μ'x:P.⟨x‖e⟩`) is peeled by the reader. A term enters `thms` or `mox` only if it has no
open site and R is empty.

**Cut formulas.** Fellowship's terms do not record the formula of a cut. The explicit
term the checker sees does. The reader obtains it, in this order: given by the caller
(the wrapper's `contr`, `core/comp/enrich.py`); synthesised from the term side
(`x`, `μ`, `λ`, `e*t`, first-order `λ`, `_T_`, an annotated site); synthesised from the
context side (`α`, `μ'`, `t*e`, co-abstraction, `(x:S).e`, `_F_`, an annotated site).
`(u,t)` and first-order `u*e` cannot be synthesised from. If none applies:
`cut_formula_unknown` with the position.

**Environment operations** (`instructions.ml:115-273`): as Fellowship, including what
looks accidental (a declared axiom silently replaces one of the same name; a sort
expression is accepted if its names are in `sign` and are not of sort `bool`, whether or
not they are sorts). The wrapper's own namespace checks stay in the wrapper.

**Proof steps.** Part B of the SPEC restates each step of `tactics.ml:250-670` as: the
term fragment it puts at the focused site, the new goals in order with their numbers, and
its refusals. It is the same table as above read from the goal instead of from the term.

**Known behaviour to copy or to list** (seed of `DIVERGENCES.org`): identity of
propositions at `axiom`/`moxia` is literal; multi-name quantifiers are not split;
annotations on variable leaves are not compared by the replay (the kernel reports a
mismatch as a warning); Fellowship aborts on instantiating a predicate variable
(`core.ml:334`, the kernel returns an error instead); `focus` crashes on first-order
goals; the `;` tacticals lose the proof term.

## 6. Ground truth and verification during implementation

Fellowship is the reference. "Sound" here means: whatever the kernel accepts, Fellowship
accepts; "complete": whatever Fellowship accepts, the kernel accepts. Both are tested,
on every fragment: propositional (`->`, `-`, `true`, `false`) in `lk`, `lj`, minimal;
first-order with sorts, functions and predicates; discourse referents; open sites of
both kinds; theorems and antitheorems; `deny`/`moxia`; affine binders.

1. **Golden corpus** (M0). A recorder on `FellowshipBackend` (`ACDC_RECORD=DIR`) writes,
   during the whole suite (`make test-all`) and all 339 scripts: (a) every command with
   the state Fellowship returned (step traces); (b) at the end of every replay or
   recording, a certificate with Fellowship's verdict, its rebuilt term and its goals.
   Deduplicated by content hash. Rejections are kept (ill-typed terms, refused steps).
   Regenerated by `make kernel-corpus`; a curated subset (≤ 5 MB) is committed.
2. **Shadow runs** of the suite (§4.4): the strongest instrument, because every command
   any test sends is compared.
3. **Generated tests** (`aida-kernel gen`, proptest strategies): random signatures;
   well-typed terms generated from the goal (so acceptance is expected); ill-typed terms
   by single mutations (swap a variable, change an annotation, wrong witness sort, reuse
   a name, drop a binder, violate the `lj` restriction, use `_F_` in minimal logic,
   refer to `_`, capture a variable). `kernel/tools/diff_fuzz.py` runs each through the
   kernel and through Fellowship's replay and compares verdicts. Disagreements are
   shrunk and triaged: kernel bug (fix), Fellowship behaviour (DIVERGENCES, author
   decides), or a fault of the term-to-tactics translation (recorded with the term).
   Random step sequences are compared state by state the same way.
4. **Checks that need no reference**: renaming proof variables preserves the verdict;
   adding unused declarations preserves it; the dual of an accepted proof of `A` is an
   accepted refutation of the dual of `A` (`core/ac/duality.py`); print-then-parse is the
   identity; the reader's explicit term re-checks.
5. **Adversarial certificates** (`kernel/tests/adversarial/`), written by Fable at the
   gates and not shown to Opus beforehand: the capture counterexample of tasks.org:3195,
   fresh-variable violations, shadowing, Peirce's law in `lj`, look-ups on the wrong side
   (a term variable naming a denial, a context variable naming a theorem), partial
   applications, ill-sorted cut formulas.
6. **Mutation testing** of the checker (`cargo mutants -p aida-kernel`): every surviving
   mutant in the rules is killed by a new test or explained in the review packet.
7. **Parser**: differential against Lark on every proposition and term of the corpus and
   on generated text, including the ambiguity cases of
   `tests/test_grammar_unambiguous.py`; `cargo fuzz` for panics.
8. **Triple verification of the whole corpus** at gates G3 and G7: every accepted
   certificate also goes through the Rocq and Vampire checks of §7 (not sampled).

## 7. The audit after cut-over

Every result of `env.check`, `env.add_theorem` and `ps.qed` is eligible. Selection is by
the hash of the certificate (so a certificate is audited at most once and tests are
reproducible): by default 1 in 50 accepted and 1 in 200 rejected
(`ACDC_AUDIT_RATE`, `ACDC_AUDIT_REJECT_RATE`; `ACDC_AUDIT=off` disables; the test suite
runs with it off except the audit's own tests). A selected certificate is written to a
queue directory (`ACDC_AUDIT_DIR`, default `~/.cache/acdc/audit/`) and the call returns.
A detached worker (`python -m wrap.audit.worker`, one instance by lock file, `nice 19`,
exits when idle) processes the queue:

1. **Fellowship.** A fresh reference `fsp` (path and SHA-256 pinned), the declarations,
   then today's replay (`InstructionsGenerationVisitor`, `Argument.execute`, shape
   comparison), kept for this purpose in `wrap/audit/fellowship_leg.py`. Accepted
   certificates must replay to the same term; rejected ones must be refused.
2. **Rocq.** For accepted certificates. The driver first *closes* the term
   (`wrap/audit/close.py`): each open site becomes an application of a fresh declared
   axiom stating the site's sequent (hypotheses as premises, variables universally
   quantified); a refutation of `P` is exported as a proof of `P -> false`; referents
   become declared constants. This rewriting exists only inside the audit's scratch
   session and exported file; it is not how AIDA represents a refutation or a site. The
   kernel must accept the closed term (else: inconclusive, "closing failed"). Fellowship
   replays it with `qed.`, `checkout proof term coq.` writes the `.v` file (patched to
   write the file and return instead of opening `xterm`/`coqtop`), and `rocq compile`
   checks it.
3. **Vampire.** The closed statement as a TPTP TFF problem (`aida-kernel tptp`): sorts,
   symbols, declared axioms, the site axioms, the statement as conjecture. Two
   encodings exist in the problem file only: a denial is written as a negated axiom,
   and `A - B` as `A & ~B`. Skipped and logged
   as "not first-order" if a symbol is used partially applied or has a higher-order
   sort. `Theorem` confirms; `CounterSatisfiable` contradicts; a time-out is
   inconclusive. For `lj` and minimal documents a classical proof is only a necessary
   condition; the log says so.

Outcomes are appended to `audit.jsonl` (verdict per check, tool versions, times).
Contradictions (Fellowship disagrees with the kernel in either direction; Vampire finds a
counter-model; Rocq rejects the exported proof) create a report directory with the
certificate, the kernel's version, each tool's input and output and a filled-in
`REPORT.md`, and an alarm file. The wrapper looks for alarm files when a session starts
and at most every few seconds afterwards: a WARNING in the log, one line in the CLI, a
diagnostic with the stable code `kernel_audit_alarm` in service results. A Rocq failure
on a term Fellowship accepted is labelled "export or Fellowship suspect". An optional
command (`ACDC_AUDIT_REPORT_CMD`, unset by default) receives the report directory, for
example to open an issue; nothing external is touched unless the author configures it.

## 8. Performance design and targets

- Propositions, first-order terms and sorts are interned in a per-session store: identity
  is one integer comparison; each node caches its free names and its renaming-invariant
  identity; substitution returns the node unchanged when the variable is not free, and
  is memoised on (proposition, variable, term).
- The checker is one pass over the term. Hypotheses and conclusions are persistent lists
  plus a scoped hash map, so look-up is constant time and an open site keeps its sequent
  without copying.
- A proof step touches the focused site only: a state is the term skeleton plus a
  persistent map from site to filling; the full term is assembled once, on demand.
- No text on the hot path: no printing of terms, no parse-back. The parser is
  hand-written with memoisation at the `*` ambiguity only.
- The interpreter lock is released during kernel work.

Targets, each measured with at least five repetitions (median, minimum, maximum), fixture
and configuration recorded in `bench/kernel-2026-12/REPORT.org`, with the equivalence
check stated (same verdicts and open sites as the Fellowship replay):

| Measure | Today (`bench/perf-2026-11`) | Target |
|---|---|---|
| Type check of the 44,969-node doubled-chain term (k = 9) | 331 s shipped, 57 s with prototype fixes | ≤ 1 s in process; ≤ 0.2 s by the command-line checker |
| Growth, k = 4 … 9 | superlinear | time per node within ±25 % |
| One proof step in the middle of the k = 8 replay | 302–636 µs round trip | ≤ 20 µs, independent of term size |
| 3,200 declarations | 89.6 s | ≤ 1 s |
| `make test` wall time | 1:15 (6 cores) | reported for both backends; no regression |

After M5 a profile of `label` and `evaluate` on the benchmark documents is recorded, so
that what remains in Python (unfolding, deep copies, enrichment) is known. Speeding that
up is not part of this plan.

## 9. Milestones and review gates

Each milestone ends with: tests run and results recorded, `tasks.org` evidence updated,
a commit on `kernel-rewrite`. Where a gate follows, Opus writes
`kernel/reviews/G<n>-packet.md` (commit range, what was built, every command run with its
result, differential statistics, changes to DIVERGENCES, deviations from this plan with
reasons, open questions), commits it, and stops. The planning session (Fable) watches
the worktree for a packet that has no review yet and then does the assessment; if that
session is gone, the author starts a Fable session with "review gate G<n> of
kernel/PLAN.md". The review is recorded in `kernel/reviews/G<n>-review.md` with PASS,
PASS WITH CONDITIONS, or FAIL; work continues only on PASS (conditions are done first).
Opus does not write or edit review files.

### M0 — Worktree, reference build, corpus, baselines
- Create the worktree and branch; `.venv`; copy this plan to `kernel/PLAN.md`; add the
  tasks of §11 to `tasks.org`.
- Reference Fellowship: native build with `bench/perf-2026-11/core-pathcopy.patch`
  (closes `aida-fsp-native-build`, `aida-fsp-instantiate-path-copying`), SHA-256
  recorded; the suite passes against it.
- Refactor `wrap/prover.py` into session + `FellowshipBackend` with no behaviour change;
  add the recorder; produce the golden corpus; report its coverage (certificates per
  fragment, logic, side; accepted/rejected; step counts per tactic).
- Confirm by search that no script or test uses the steps of decision 10; list every
  test that asserts on Fellowship's wording or goal display.
- Install Rocq 9.x and Vampire 5.x, versions recorded. **Export trial:** on 200 accepted
  corpus certificates (linear and non-linear, both sides, with sites), run the Rocq
  check of §7 with the exporter as it is plus the batch-output patch; report how many
  compile and why the others fail.
- Baselines: `replay_scale.py` k = 4 … 9 and `make test` timings, five runs.

**Gate G0.** Opus prepares: coverage report, export-trial report, baselines, the
`wrap/prover.py` diff. Fable checks: the recorder captures rejections and step traces
(spot-replays 20 certificates by hand against `fsp`); every fragment of §6 has
certificates, and names the gaps the generators must fill; the backend refactor is
behaviour-preserving (suite result identical); decides, with the author, the scope of
exporter fixes from the trial's failure classes.

### M1 — Specification
- `kernel/SPEC.org`: Part A the checker's rules (§5 completed, each with the line of
  `tactics.ml`/`core.ml`/`instructions.ml` it copies and one accepting and one rejecting
  example certificate); Part B the proof steps; Part C syntax (grammar, printing
  conventions, precedence); Part D error codes with Fellowship's wording; Part E
  certificate and tuple-tree formats; Part F what the reader infers.
- `kernel/DIVERGENCES.org` seeded from §5.

**Gate G1 (the most important one).** Fable reads SPEC Parts A and B against the OCaml
line by line, re-derives each rule independently, runs the example certificates through
Fellowship, and writes the first adversarial certificates. An error here is copied into
everything after it.

### M2 — Syntax layer
- `aida-kernel` data and store; `aida-elab` lexer, parser, printer, substitution, sort
  inference, referent sorts, `~`/`-` replacement.
- Tests: parser against Lark on the corpus and generated text (identical trees); print
  then parse; printer against Fellowship's printed propositions and terms in the step
  traces (identical text); substitution against `core/ac/prop.py` and against
  Fellowship (`elim [t]` probes), names included; sort errors against Fellowship's.
  `cargo fuzz` 10 minutes without a panic.

### M3 — Checker, propositional fragment
- `check` for `->`, `-`, `true`, `false`, cuts, sites, `lk`/`lj`/minimal, affine binders,
  theorems and antitheorems, `thms`/`mox` look-up; cut inference; root wrapper;
  `aida-kernel check`.
- Tests: all propositional certificates of the corpus (identical verdicts, sites and
  site sequents); ≥ 20,000 generated certificates through `diff_fuzz.py` with no
  untriaged disagreement; the reference-free checks of §6.4; mutation testing.

**Gate G2.** Fable reads the checker in full against SPEC (a table rule ↔ function ↔
tests in the packet), runs `cargo mutants` itself and inspects survivors, runs unseen
adversarial certificates, checks the lints and that no test or expected verdict was
weakened (`git log -p` on the corpus and tests; search for ignored tests), confirms
linear growth on generated chains.

### M4 — Checker, first-order fragment
- Quantifier rules, first-order terms, sorts, Ξ, discourse referents, resolution of the
  `λ`/`*`/pair ambiguities; TPTP writer.
- Tests: first-order certificates of the corpus (`tests/first_order`, `tests/discourse`,
  `eval/literature3`, `lib/`); generated first-order certificates with emphasis on
  capture and freshness; mutation testing again.
- Triple verification of every accepted corpus certificate (Rocq within the scope
  agreed at G0, Vampire); results tabulated.

**Gate G3.** Fable: adversarial suite for capture and fresh-variable conditions; reviews
substitution and the quantifier rules line by line; examines every certificate where
Rocq or Vampire did not confirm; checks the TPTP encoding on hand-made problems with
known status (provable, counter-satisfiable).

### M5 — Python binding, parser swap, direct type check
- `aida-kernel-py` with maturin; `make kernel` and `make install` build it;
  `core/ac/kernel_tree.py`.
- `ACDC_PARSER=lark|kernel|shadow`: `core/ac/syntax.py` `parse`, `Prop.parse` and
  `parse_proof_term` can use the kernel's parser; Lark stays as the reference.
- `ACDC_TYPECHECK_ROUTE`: `typecheck` and `typecheck_shared` call `env.check` on an
  environment built from `doc.declarations`; the spelling fallback to the expanded
  check (`wrap/service.py`, `SharedDebate.spelling_clashes`) is not needed on the direct
  route and is switched off there.
- Suite green with `shadow` for both switches (`make test-all`), zero mismatches.
- Benchmarks of §8, first table; profile of what remains.

**Gate G4.** Fable: reproduces the benchmark table; reads the binding for lock handling,
panic conversion and deep-term safety (a 100,000-node chain must not crash the
interpreter); reviews the shadow comparator for blind spots (what it normalises away);
confirms the direct route reports the same refusals as the replay on the 30 statements
rejected by both in the stage-2 evidence of `aida-shared-subarguments`.

### M6 — The environment moves to the kernel
- `Document.env`; `declare`/`deny` and the logic head go through `Env`;
  `register`, `adopt`, registered debates and `qed` use `env.check`/`add_theorem`;
  `doc.declarations` derived; debate sessions on derived environments (no child
  process under `ACDC_BACKEND=kernel`).
- Suite green under `shadow`.

### M7 — Proof-state engine and the kernel backend
- `aida-proofstate`; `KernelBackend`; `wrap/goal_display.py`, `wrap/messages.py`;
  recordings hold proof states; the REPL's live steps and `tactic neg`/`coneg` run on
  it unchanged (they call `send`).
- Tests: every step trace of the corpus replayed through the engine, state by state
  (goal numbers, order, focus, names, messages by code and wording); random step
  sequences against Fellowship; the whole suite and all scripts under
  `ACDC_BACKEND=kernel` with no `fsp` process started (asserted), and under `shadow`
  with zero mismatches; `make test-all`.

**Gate G5.** Fable: reads the engine against SPEC Part B; verifies that `qed` cannot
store a theorem without the checker (by reading and by a deliberately wrong step
injected in a test build: the checker must refuse); runs the suite under `kernel`
itself; reviews the message table against Fellowship's wording; checks DIVERGENCES is
complete for decision 10.

### M8 — The audit
- `wrap/audit/`: selection, queue, worker, the three checks, closing, log, reports,
  alarms, the optional report command; `README.md` section.
- Tests: unit tests per part; an end-to-end test with rate 1 on a small script; fault
  injection (below).

**Gate G6.** Fable builds three deliberately wrong kernels on a scratch branch (the
fresh-variable check removed; `Δ↓` not applied in `lj`; `==` replaced by "always
equal") and confirms that each is caught by shadow runs and that the audit raises an
alarm through at least the Fellowship check and one of Rocq/Vampire on a suitable
certificate; confirms the audit never blocks (a session with a stalled worker behaves
normally) and that a missing tool is logged, not fatal.

### M9 — Cut-over
- Defaults: `ACDC_BACKEND=kernel`, `ACDC_TYPECHECK_ROUTE=direct`, `ACDC_PARSER=kernel`,
  audit on. `fsp` becomes optional (the Fellowship route, the audit and shadow runs);
  `pexpect` and `lark` move to an extra. `acdc --backend fellowship` keeps the old route
  whole; `make test-fellowship` runs the suite on it, so it stays tested after the
  merge. README documents the option and what it needs. Obsolete switches (`FSP_BATCH_REPLAY`, `FSP_QUIET_REPLAY`, `ACDC_TRANSPORT`,
  `ACDC_TIMEOUT`/`ACDC_GRACE` for the kernel backend) are documented as applying to the
  Fellowship backend only.
- Documentation: `README.md`, `wrap/README.md`, `core/README.md`,
  `docs/dui-integration.md` (sessions no longer own a process). Minicourse texts are
  not rewritten; a list of passages that mention Fellowship's role is given to the
  author.
- Final benchmarks and report; triple verification of the whole corpus once more;
  `tasks.org` evidence; proposals of §11.

**Gate G7.** Fable and the author: final read of the diff against `main`; the suite
under all three backends; the benchmark report; DIVERGENCES presented for the author's
decisions; then the author decides on the merge.

Rough size: 20–25 Opus sessions and 8 reviews.

## 10. Rules for the implementing model

- At the start of a session read `AGENTS.md`, `kernel/PLAN.md`, `kernel/SPEC.org`,
  `kernel/DIVERGENCES.org`, the last review, `git status` and recent history. Work only
  in `../fellowship-mod-kernel`. One milestone at a time; do not pass a gate.
- Fellowship decides. Never change an expected verdict in the corpus, never weaken or
  skip a differential test, never special-case a fixture. A disagreement is fixed in the
  kernel or entered in DIVERGENCES with a minimal certificate; only the author keeps a
  difference. Where Fellowship crashes, the kernel returns an error and the case is
  listed.
- Stop and report to the author when: a SPEC rule looks wrong or ambiguous; Fellowship
  accepts something that looks logically invalid; a change visible to users of the
  wrapper would be needed; a gate criterion cannot be met; more than ten disagreements
  are untriaged.
- Follow `AGENTS.md`: focused tests for every change; `make test-all` before commits in
  M5, M6, M7, M9 (they touch the paths of sharing, unfolding and evaluation);
  performance claims only with fixture, configuration and repeated timings; no edits to
  `papers/`; no push, merge or external change; the end-of-session protocol.
- Use the author's vocabulary in notes and messages (statement, site, obligation,
  delegation, argument, debate); do not justify a design choice by what another
  framework does.

## 11. `tasks.org` and synchronisation (proposed; added in M0)

Under "Performance and architecture", a parent `aida-kernel-rewrite` (important, not
urgent, Q2) and one task per milestone, each with the OUTCOME and VERIFY of §9:
`aida-kernel-ground-truth`, `aida-kernel-spec`, `aida-kernel-syntax`,
`aida-kernel-checker-propositional`, `aida-kernel-checker-first-order`,
`aida-kernel-python-binding`, `aida-kernel-environment`, `aida-kernel-proof-steps`,
`aida-kernel-audit`, `aida-kernel-cutover`. Only the first is `NEXT`; the others are
`BACKLOG` with `BLOCKED_BY`.

Existing tasks: `aida-certificate-checking-architecture` is realised by M5 (closed there
with its evidence). At M9, proposed to the author as obsolete or to be rewritten:
`aida-pexpect-read-window`, `aida-typecheck-parse-back-cost`,
`aida-negation-spelling-in-unfolding`, `aida-logic-in-machine-payload`,
`aida-declaration-name-leak`, `aida-fellowship-focus-firstorder-crash`,
`aida-fellowship-higher-order-instantiation`, `aida-fsp-reserved-word-messages`.
`aida-superdeduction` and `aida-tactic-registration` are unaffected in design: computed
rules drive the proof-state engine as they would drive Fellowship.

PhD-wide: propose to the author a task in the supervision repository
(`/Users/maxrapp/Work/Uni/phd/rapp_max/project/tasks.org`) for the outcome "AIDA's
kernel replaced and audited", linked by reciprocal `SYNC_WITH`. Not edited by the agent.

## 12. Risks

| Risk | Handling |
|---|---|
| The reference path (term → tactics → Fellowship) has had translation faults | Triage class of its own in §6.3; step traces and shadow runs do not depend on it |
| Fellowship's Rocq export may fail on classical terms (its excluded-middle rewriting has probably never met Rocq 9) | Export trial in M0; scope decided at G0; at minimum the linear terms that `dixi` registers; the Fellowship and Vampire checks do not depend on it |
| A kernel crash would take the Python process down | No `unsafe`, no panics in the checker by lint; panics elsewhere converted to exceptions; `stacker`; fuzzing; the command-line checker as a fallback for isolation |
| Tests pin Fellowship's wording and goal display | Inventory in M0; wording table reviewed at G5 |
| Copying accidental behaviour entrenches it | DIVERGENCES, decided by the author at G7 |
| Python then dominates run time | Profile after M5, reported; out of scope |
| Packaging (`pipx install .` needs the extension) | `make install` builds it; wheels and publishing are a later decision of the author |

## 13. Verification of the finished work

In `../fellowship-mod-kernel`:

```bash
cargo test --workspace --manifest-path kernel/Cargo.toml
cargo mutants -p aida-kernel --manifest-path kernel/Cargo.toml        # no unexplained survivor
make kernel-corpus && kernel/tools/run_corpus.py                      # verdicts and sites identical
kernel/tools/diff_fuzz.py --count 20000                               # no untriaged disagreement
ACDC_BACKEND=shadow ACDC_TYPECHECK_ROUTE=shadow ACDC_PARSER=shadow make test-all   # zero mismatches
ACDC_BACKEND=kernel make test-all                                     # no fsp process started
make test-perf
kernel/tools/triple_verify.py kernel/corpus                           # Fellowship, Rocq, Vampire on every accepted certificate
python bench/kernel-2026-12/run.py                                    # the table of §8, five runs each
ACDC_AUDIT_RATE=1 .venv/bin/acdc --script tests/debates.fspy && tail ~/.cache/acdc/audit/audit.jsonl
.venv/bin/acdc --interactive --load tests/demo/01_arguments.fspy      # live steps on the kernel backend
```

## 14. Critical files

- Reference behaviour: `wrap/fellowship/tactics.ml` (rules), `core.ml` (data,
  substitution, sorts, referents, printing), `instructions.ml` (declarations, theorems,
  `qed`), `parser.mly`, `lexer.mll`, `machine.ml` (state layout),
  `interpreter_proof_terms.ml` and `interpreter.ml:236-306` (Rocq export; the only OCaml
  to be patched).
- Wrapper, changed: `wrap/prover.py` (session/backend split), `core/dc/argument.py`
  (27 call sites of the backend; `_parse_proof_state`), `core/dc/typecheck.py`,
  `wrap/document.py`, `wrap/debate_session.py`, `wrap/interpreter.py`,
  `wrap/service.py` (type-check callers at 1571, 1751, 1814), `wrap/cli.py`
  (`setup_prover`, `resolve_fsp_path`), `core/ac/syntax.py`, `core/ac/prop.py`,
  `tests/conftest.py`, `Makefile`, `pyproject.toml`.
- Wrapper, reused as is: `core/ac/instructions.py` and `core/comp/enrich.py` (the
  replay, kept for the audit and shadow runs), `core/ac/resolve.py`,
  `core/ac/referents.py`, `core/ac/derived.py`, `core/ac/duality.py`,
  `core/dc/tactics.py`, `bench/perf-2026-11/` (builds, patch, `replay_scale.py`),
  `bench/gen.py`, `tests/test_share.py` `random_document`.
- New: `kernel/` (workspace, SPEC, DIVERGENCES, reviews, corpus, tools),
  `wrap/backends/`, `wrap/goal_display.py`, `wrap/messages.py`,
  `core/ac/kernel_tree.py`, `wrap/audit/`, `bench/kernel-2026-12/`.

## 15. Amendments from the gate reviews

Added by the plan's author (Fable) at the reviews; they take precedence over the text
above. Each is explained in the review named.

### From G0 (`kernel/reviews/G0-review.md`, 2026-12-06)

1. **Vampire's check can be empty, and must say so** (sections 7 and 9, M4 and M8).
   Closing a term turns each open site into an axiom; a term that cuts an open proof of
   `A` against an open refutation of `A` yields axioms that contradict each other, and
   Vampire then confirms any statement. The Vampire check first runs on the axioms
   alone; if they are refutable, its result for that certificate is "no information
   (site axioms contradict each other)": neither a confirmation nor an alarm.
2. **Certificate format** (section 9, M1; SPEC Part E). The kernel's own certificate
   holds: logic, declarations, statement and side, referents, the explicit term (every
   cut with its formula), the expected verdict, the expected sites with their sequents.
   The Fellowship script and its step trace stay beside it under the same id. For an
   attempt that was not sent as a term, the explicit term is built from the trace
   (Fellowship's final term for the shape, the `cut (A) x` commands for the formulas) by
   `kernel/tools/trace_to_cert.py`.
3. **Site axioms leave out the site's conclusions** (section 7). Sound for the Rocq
   check; for Vampire, amendment 1 guards against the stronger axioms.
4. **Baselines** (section 8). "Today" is what M0 measured on the reference build
   (`bench/kernel-2026-12/baselines-m0.org`): 128.5 s for the k = 9 check with the
   wrapper's defaults, 61.9 s with the pexpect fix; 330–351 µs per step; `make test`
   159.6 s. Targets unchanged. The 3,200-declaration figure is measured on the reference
   build in M5.
5. **Conditions carried into M1** (checked at G1): the refusal census; recorded examples
   for every rule in every logic, in `kernel/corpus-src/`; `replay_cert.py` compares the
   step and message of a refusal; the reference binary is pinned by
   `kernel/reference-fsp.sha256` and every tool uses this checkout's `fsp` whatever
   `ACDC_FSP` says. Details in the review, section 4.
6. **The Rocq exporter** (decision 4, M4): scope to be decided by the author from the
   review's section 5.1. Until then nothing in the exporter is changed beyond the batch
   output.

### From the preparation of G1 (`kernel/reviews/G1-notice-fellowship-unsound.md`, 2026-12-06)

7. **Two cases where the kernel refuses what Fellowship accepts** (decided by the author;
   overrides decision 5 for these cases only). The reference prover accepts wrong proofs
   (a) when a first-order variable is named `_`, which escapes the fresh-name test but is
   still added to the variables in scope, and (b) when a step on a quantifier binding
   several names substitutes in the body and binds the remaining names again, capturing
   the new variable. The table of §5 copied both and is superseded there:
   - a first-order variable is never `_`: the rules `λx:S.t` and `(x:S).e`, and the
     steps that introduce such a variable, refuse it with an error code of their own;
     `fresh(x)` exempts `_` at the binders of propositions only;
   - all four quantifier rules instantiate the first name by substituting in the
     quantifier that remains, `(Q ns:S, B)[n:=u]`, not in its body.
   Both are entries of `DIVERGENCES.org` marked as decided, with the scripts of
   `kernel/reviews/G1-notice-checks/` as examples. The comparison tools (§4.4, §6.3) get
   a third outcome beside agreement and mismatch: a listed divergence.
8. **Looking for more.** The M1 packet reports, under its own heading, the search for
   further cases of the same shape (a test that exempts a name; a substitution applied to
   a part of a node), found or not. Rule 10 is unchanged.

### From G1 (`kernel/reviews/G1-review.md`, 2026-12-06)

9. **The corpus cannot test refusals of terms.** Fellowship never checks a term, so every
   corpus certificate's verdict is "accepted" except the listed divergences. M3's
   "identical verdicts" on the corpus tests acceptance and site sequents. Refusals are
   tested by the comparison through the replay (`diff_fuzz.py`), by
   `kernel/tests/adversarial/terms/`, and by the terms the wrapper sent: `trace_to_cert.py`
   writes each sent term in the kernel's syntax with a verdict line of its own (M3).
10. **Sites.** The variables of a site are compared as a set (one term can come from steps
    that list them in different orders). The kind of a site is the one the term shows; the
    mark of a goal in the proof-state engine is copied from Fellowship and may differ.
11. **Conditions carried into M2 and M3** (checked at G2): the corrections of SPEC and
    DIVERGENCES listed in the review, section 4; `make kernel-corpus` runs
    `kernel/tests/adversarial/steps`; expected verdicts under `kernel/tests/adversarial/`
    are never edited.

### Decisions of the author after G1 (2026-12-06)

12. **Rocq exporter (decision 4, item 6 above): decided.** Three printing fixes in the
    reference's exporter (`interpreter.ml`, `interpreter_proof_terms.ml`): the header line
    for `classic`, the pattern of `ex_intro`, and the predicate printed at an existential
    introduction (the one before substitution). Denials are not exported by Fellowship:
    the audit's closing step (§7, `wrap/audit/close.py`) declares a denial `d : P` as an
    axiom `P -> false` and rewrites `moxia d`. The export trial of M0 is run again in M4.
    Classes of terms the exporter still cannot handle are logged as "export not
    supported", never as a contradiction. Nothing else in the exporter changes; the
    proof-checking code stays frozen. The pin file gets the hashes of the rebuilt
    binaries (both machines), after the corpus replays on them without a difference.
13. **A logic switch inside a proof: the kernel refuses it and keeps the proof** (for now).
    Fellowship gives the same note but abandons the proof (`instructions.ml:120`,
    `kernel/tests/adversarial/steps/01-late-logic-switch.fsp`). A DIVERGENCES entry
    marked as decided; the kernel's answers to the commands after the switch differ from
    the recorded ones from that step on.
14. **Steps at a delegated site make obligations.** The author: goals made by working
    further on a delegation cannot in general be delegations (a cut could prove the
    delegated statement from an unrelated contradiction, which would then be delegated
    too). In the proof-state engine a goal made by a step at a delegated goal is an
    obligation, as the term already shows (`?m.1`); only `by default` makes a
    delegation. Fellowship marks such goals as delegations
    (`kernel/tests/adversarial/steps/03-delegated-goal-children.fsp`): a DIVERGENCES
    entry marked as decided. Amendment 10 stands: a site's kind is the term's.
15. **Quantifiers binding several names: confirmed** as amendment 7 has it (substitution
    in the quantifier that remains; no refusal of the name).
16. **Adversarial step scripts and decided divergences.** For 13 and 14 the implementing
    model may add the divergence directive line (`(* divergence D-NN: … *)`) to
    `steps/01-late-logic-switch.fsp` and `steps/03-delegated-goal-children.fsp`. Nothing
    else in those files changes: the expectations stay what Fellowship answers.
17. **ILTP licence.** Before the G2 packet: read the licence of the ILTP library (and of
    the TPTP problems it contains) and report in the packet what it permits for the
    translated scripts and their recorded traces in the committed subset, quoting the
    text. If redistribution is not clearly permitted, take those traces out of the
    committed subset (they stay reproducible from the pinned download) and say so.
18. **The questions left from G0: decided** (2026-12-06, on `main`, not on this branch).
    The batch hang is recorded as task `aida-batch-send-hangs` on `main` and not fixed;
    it is reviewed at M9, when the path belongs to the Fellowship route only. On `main`
    the Makefile's test targets now set `ACDC_FSP` to the checkout's own
    `wrap/fellowship/fsp` (`TEST_FSP` overrides); this branch gets the change when it
    takes `main`, and until then its packets keep stating the binary of every run. The
    tracked binary is decided at G7; the reviewer's recommendation is to track none and
    build it in `make install`, the pin file naming the reference builds. The ten tests
    that fail on `main` are known there (`tasks.org`, evidence under the unfolder's
    tasks) and are not this branch's to fix.
19. **Mutation testing counts only where the mutants compile and the corpus is among the
    tests** (gate G2, amends §6.6). At G2 the checker's result type was abbreviated, so 79 of
    the 115 mutants of `check.rs` did not compile and no "this check always succeeds" mutant
    was run; and the committed corpus was not among the tests the mutation run executes. From
    now on a packet gives, per file, the mutants caught, missed, timed out and not compiled,
    and the Rust tests check the committed corpus certificates. At every checker gate the
    reviewer also makes wrong checkers by hand (`kernel/reviews/G2-review-checks/hand_mutants.py`).
20. **Growth is measured on the text route too** (amends §8). From G3 on the evidence includes
    `aida-kernel check` on generated certificates of the four shapes of
    `kernel/reviews/G2-review-checks/growth_text.py` (chain of `λ`, chain of first-order `λ`,
    nested cuts, a long `*`), time per node within ±25 % from 5,000 to 40,000. The parser's
    nesting limit is stated in SPEC Part C and admits the 44,969-node benchmark term.
21. **Open, for the author: quantifiers over propositions, predicates and sorts**
    (`kernel/reviews/G2-notice-predicate-variables.md`). Fellowship does not instantiate such
    a variable under an inner quantifier and so accepts a proof of a statement that does not
    follow; the kernel copies this until the author decides. The reviewer recommends that the
    kernel refuse the four quantifier rules for a quantifier whose sort ends in `bool` or is
    `type`. The two certificates in `kernel/tests/adversarial/pending/` wait for the decision.
22. **Open, for the author to confirm**: the two decisions the G2 packet reports as taken
    during M3 (a term rebuilt by Fellowship has its `thesis` wrapper verified and peeled
    whatever the body uses, a caller's term only when the binder is unused, SPEC F.5; a
    recorded proof that uses a step for `/\` or `\/` keeps Fellowship's verdict and is marked
    `fragment outside …`, SPEC E.1). The reviewer finds both sound.
23. **For G4**: the checker, substitution, comparison up to bound names and the release of a
    term recurse once per level, and `check_statement` copies the signature on every call.
    The binding must not end the interpreter on a 100,000-node chain (§9, G4), without a new
    dependency in `aida-kernel`; the signature copy is measured in the declaration benchmark.
24. **Open, for the author: a renamed binder and the other names of its quantifier** (gate G3;
    D-16, the question of amendment 8). Fellowship's substitution may give a captured binder
    the name of another, unused name of the same quantifier (`forall a,a2:N, R a e` with
    `e := a` gives `forall a2,a2:N, R a2 a`), and the kernel copies it. The result is
    equivalent to the instance but is not the instance: the kernel accepts a proof that Rocq
    refuses (`kernel/tests/adversarial/pending/rename-own-unused-name.cert`, G3 review 2.2).
    The reviewer recommends that the new name also avoid the quantifier's own names.
25. **Open, for the author: the Rocq exporter** (gate G3, packet questions 4 and 5). The
    reviewer recommends one more header line, `Arguments ex_intro _ _ & _ _.` (58 corpus
    certificates compile only with it), and fixing the two printing faults of subtraction
    (124 certificates: the conclusion bound by a co-abstraction is not applied; a binder
    without a type). This departs from the G0 review's advice (5.1), which took the class for
    a rewrite of the exporter.
26. **The audit's checks** (gate G3, amends §7; for M8, checked at G6). (a) Whether a
    certificate is outside what the Rocq export supports is decided from the certificate, by
    a stated rule, and logged as "not checked by Rocq"; a refusal by Rocq is never filed as
    "not supported" afterwards because of what the certificate contains. (b) Where the
    declared axioms, denials and site axioms contradict, Vampire gives no information (a
    third of the corpus); the problem may be restricted to the axioms the term names.
    (c) A closing that uses `_F_` in a minimal-logic certificate is checked in full logic,
    and the log says so. (d) TFF sorts are non-empty; a confirmation by Vampire is a necessary
    condition only.
27. **Rocq and Vampire on the Mac Mini** (the author, 2026-12-07). The implementer installs
    both there; the triple check and the export trial then run on the Mac Mini, and the G4
    packet has the triple check's tables from it (G3 review, condition 3).
28. **The direct type check compares the sites** (gate G4, amends §9 M5 and M6). The kernel
    reports each site with its sequent; the direct route compares kind, side and proposition
    with the site of the term, in order, and refuses on a difference, as the replay did
    through the rebuilt term (G4 review 2.1, condition 2). Open, for the author: a site
    without a proposition, which the replay refuses and the kernel has no objection to; the
    reviewer recommends refusing it. The direct route also writes sorts as Fellowship's
    language reads them, with brackets (review 2.2, condition 3).
29. **The reader of the wrapper's grammar is Lark's, or the differences are listed** (gate
    G4, amends §6.7). The readers are compared on generated and on short texts, not only on
    the texts the suite parses (`kernel/reviews/G4-review-checks/parser_fuzz.py`); a text
    one reads and the other refuses, or reads differently, is mended or entered in
    DIVERGENCES for the author before `ACDC_PARSER=kernel` becomes the default (M9). Both
    readers bound the depth of the tree they build, not only of the brackets (review 2.4,
    condition 5).
30. **Wrong terms in every shadow run** (gate G4, amends §4.4, §6.2 and the criteria of M6
    and M7). The suite contains almost no wrong term, so a shadow run of it cannot notice a
    kernel that accepts too much. Every shadow run a packet reports is accompanied by the
    comparison of the two routes on changed terms
    (`kernel/reviews/G4-review-checks/route_mutants.py`, to be taken into `kernel/tools/`),
    and, for M7, by step sequences that go wrong. The mismatch log must not exist after the
    run; a tree that differs is counted apart from "both read" (review 2.5, condition 6).
31. **The author's decisions at G4** (2026-12-07). (a) On the direct route a site without a
    proposition is refused, as the replay refuses it; the open question of item 28 is
    closed, and G4 condition 2 stands as written. (b) The implementer follows up on
    `wrap/debate_session.declaration_command` writing a sort that takes a function with
    parentheses, which Fellowship's language does not read (G4 review 2.2): test whether a
    registered debate in such a document fails today, record the result in a task in
    `tasks.org`, and mend the function on `kernel-rewrite` with G4 condition 3; nothing is
    changed on `main` without the author. (c) `cargo-mutants` 27.1.0 is installed again on
    the Mac Mini, in `~/.cargo/bin` (`cargo install cargo-mutants --version 27.1.0
    --locked`, by the reviewing session). (d) The eight tests that fail with eight workers
    and pass with ten (G4 review 2.7) are noted, not decided.
32. **The author's decisions on the questions open since G2 and G3** (2026-12-08).
    (a) *Item 21, decided:* the kernel refuses the four quantifier rules for a quantifier
    whose sort ends in `bool` or is `type`. This departs from Fellowship by decision; it is
    entered in DIVERGENCES with the two certificates of
    `kernel/tests/adversarial/pending/`, which move into the tests with the verdict
    `refused`.
    (b) *Item 22, confirmed:* both decisions taken during M3 stand (the `thesis` wrapper,
    SPEC F.5; the marking `fragment outside …`, SPEC E.1).
    (c) *Item 24, decided:* the new name of a renamed binder also avoids the quantifier's own
    names. Entered in DIVERGENCES; `pending/rename-own-unused-name.cert` moves into the
    tests with the verdict the kernel then gives.
    (d) *Item 25, decided:* the Rocq exporter gets the header line
    `Arguments ex_intro _ _ & _ _.`, and its two printing faults of subtraction are mended.
    Nothing else in Fellowship changes; the new builds are pinned on both machines after
    the corpus replays on them as recorded, as at M4.
    (e) `kernel/HANDOFF.md` is not committed and can be deleted.
    (f) The wording of `Affine_first_order_binder` is accepted. A printer mode that
    reproduces Fellowship's printing exactly is wanted.
    *Order and evidence (the plan's author):* (a) and (c) change `aida-kernel` and are done
    after the G4 conditions and before M6's own work; the note
    `kernel/reviews/G4-conditions.md` reports them with the mutation table again, the
    committed and the full corpus (every certificate whose verdict changes is listed, with
    its divergence), the generator on 3,000 seeds, and the reviewer's 95 certificates. (d)
    is done by M8 at the latest and reported with the triple check and the export trial
    run again on the Mac Mini. The printer mode of (f) is done with M7 and reported in the
    G5 packet. The implementer does not wait for a review of the note before M6; the
    reviewer reads it when it is committed and writes if something has to be redone.
33. **The audit is built once, on main** (the author, 2026-12-08; amends §7 and M8). The
    machinery of §7 - selection by hash, the queue directory, the detached worker under a
    lock file at `nice 19`, `audit.jsonl`, report directories, alarm files and how a
    session surfaces them - is built on main as a general audit, `wrap/audit/` (tasks.org
    `aida-audit-architecture`). Its first client is the cross-check of the two ADF solvers
    (adf-bdd and BAss, both untrusted; `aida-labeller-cross-audit`). M8 merges main and
    registers the kernel's certificates as one more kind of result, with the Fellowship,
    Rocq and Vampire checks of §7 as that kind's checks; it builds no queue or worker of
    its own. The settings take the general names (`ACDC_AUDIT`, `ACDC_AUDIT_RATE_<KIND>`,
    `ACDC_AUDIT_DIR`), and the service diagnostic is `audit_alarm`, the kind named in it,
    in place of `kernel_audit_alarm`. The optional report command of §7 becomes the
    general issue hook (`ACDC_AUDIT_ISSUES=github`), which opens one issue per report in
    the *public* repository rappatoni/fellowship-mod. The kernel's check must therefore
    supply a public body without statement text (the kind, the verdicts, the tool
    versions, hashes; the certificate stays in the local report). Gate G6 checks this as
    well.
34. **What M6 and M7 leave for M9** (gate G5, amends §9 M6, M7 and M9; the reviewer's
    proposal, *waiting for the author's word*). Four pieces are deferred by the G5 packet
    and are due before cut-over, each a task in `tasks.org` that blocks M9 and a row of the
    G7 packet: (a) a recording completes from the proof state it holds, with no replay at
    `dixi`; (b) a registered debate's session derives its environment from its parent's,
    with no replay of declarations; (c) the kernel backend hands the wrapper the term as a
    tree (`proof-term-tree`, §4.4), so that no printed term is parsed on the path of a step;
    (d) backend, parser and type-check route are settings of a session, not only of the
    process. The comparison of the two backends files a difference under a listed
    divergence only by an exact prediction, compares goals in quiet mode too, and comes back
    in step after a logic switch inside a proof (G5 review, conditions 2 and 3).
35. **The author's decisions at G5** (2026-12-08). (a) The four deferrals of item 34 are
    accepted: due before cut-over (M9), each a task that blocks M9, reported in the G7
    packet. (b) D-22 (the kernel lists denials by name) and D-23 (the kernel backend's text
    for people has no "Natural language" paragraph and no `Line 1, character 1:` line) are
    accepted as they are. (c) `main` is merged into `kernel-rewrite` so that M8 can plug
    into the general audit (item 33). The implementer merges locally, after the G5
    conditions and before M8's own work, resolves conflicts in favour of neither side
    silently (each conflict and its resolution is listed in the G5 conditions note or the
    G6 packet), and runs the whole suite on the three backends afterwards. Nothing is
    pushed; `kernel-rewrite` is not merged into `main` before G7.
36. **What the audit can contradict** (gate G6, amends §7 and §9 G6; accepted by
    the author for version 1 on 2026-12-08). A fault of the kernel in `lj` (or in
    minimal logic) can be contradicted by the Fellowship check only: Vampire decides
    classical validity, and the Rocq file is written by Fellowship after its own replay,
    so Rocq is asked only where Fellowship accepts. Rocq therefore guards against
    Fellowship and the kernel being wrong together, Vampire against a classically invalid
    statement, Fellowship against everything else. This is accepted for version 1 and
    stated in the audit's README. A time-out of a tool ends the tool's whole process
    group (G6 review, condition 2).
37. **The author's decisions on the divergences** (2026-12-09, after G7, before the merge;
    `kernel/DIVERGENCES.org`). On `kernel-rewrite`, before the merge, the kernel changes:
    D-01, propositions are the same up to renaming of bound names; D-02, a quantifier over
    several names is read as nested quantifiers, one name each (an AST of single-name
    quantifiers; the printing still merges them as Fellowship does); D-03, a leaf's
    annotation is checked against its binder and a wrong one refused; D-05, only names of
    sort `type` (and arrows between sorts) are sorts, since only inhabitable kinds may be
    used as sorts; D-06, `declare` and `deny` refuse `_`; D-08, a taken name is refused,
    not replaced; D-04 and D-17, a binder that takes a theorem's or denial's name is kept
    and warned about; D-20, the kernel stays first-order and refuses quantifiers over
    propositions, predicates and sorts (a later extension to higher order is a task);
    D-11, `axiom` and `moxia` behave exactly dually and stay distinct, so that users
    internalize the proof/refutation duality: `axiom` closes only a proof goal, with a
    hypothesis or a theorem, `moxia` only a refutation goal, with a conclusion or a denial;
    without a name `axiom` tries the hypotheses, then the theorems, `moxia` the conclusions,
    then the denials, every one of the goal's proposition; the wrong side is refused with a
    message naming the other step (settled 2026-12-09). D-12 stays as it is. For
    Fellowship, tasks on `main` (`tasks.org`): D-15, D-16, D-19 (existing tasks, confirmed),
    D-21, D-05, D-06, D-08, D-20, D-11; the higher-order extension is
    `aida-higher-order-quantification` (Kirchner's thesis is first-order, Figure 1.1: no
    quantifier over `bool`; it names higher order as future work and gives first-order classes
    as an alternative, chapter 8).
    *Done* (2026-12-09, on the MacBook while the Mac Mini was away): the kernel's environment
    (D-05, D-06, D-08, D-20 in any proposition), identity up to bound names (D-01), one name
    per quantifier with merged printing (D-02), the dual `axiom`/`moxia` (D-11), the warnings
    (D-04, D-17), and the wrapper's check of leaf annotations (D-03). Consequences, each
    recorded where it is checked: four reviewers' certificates are superseded by these
    decisions (`kernel/tests/superseded-by-decision.txt`; the certificates are unchanged);
    the corpus certificates whose environment the kernel now refuses are listed divergences
    of the environment, derived by `check_corpus.py` (22), and one sent term is a decided
    divergence (`kernel/corpus/decided-divergences.txt`, D-01); site lines compare
    propositions up to bound names; the shadow comparison classifies the new divergences
    (`wrap/backends/compare.py`); the wrapper's canonical form has one quantifier per name;
    `axiom` at a refutation goal became `moxia` in the scripts that had it (tests, `lib/`,
    `eval/`, found and checked by running them) and in the generators (`tactic coneg`,
    `bench/gen.py`, `eval/scaling.py`, `eval/dung.py`, `eval/adf_crosscheck.py`,
    `eval/tweety/tw2fspy.py`).
