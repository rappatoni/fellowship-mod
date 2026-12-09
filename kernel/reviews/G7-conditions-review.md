# The G7 conditions: the reviewer's reading of the note

AI-written (Claude Fable 5.2, the reviewing session), 2026-12-09. Note: `G7-conditions.md` at
`08cac2f`; range read `2c59523..08cac2f` (the whole diff). Rerun by me on a fresh archive of
`08cac2f` on the Mac Mini, with the Mini's pinned Fellowship (`24d0a5ae…`) and a module and
command-line tool built from the archive (`G7-conditions-review-checks/`).

## Result: the conditions are done; gate G7 is passed

| Condition | Read | Rerun by me | Result |
|---|---|---|---|
| 1. The review committed unchanged | `2c59523` | — | done |
| 2. The audit bounds its cost | `wrap/audit/process.py` (`run`, `group_memory_mb`), `wrap/audit/kernel.py` (`too_large`, the two checks), `term_size` in `cert.rs` and the module | the audit's tests (78 pass); my `audit_big.py` on the benchmark term, on the defaults and with the size bound lifted under the bounds an 8 GB machine gets (`audit-big.log`) | defaults: 0.2 s, "too large: 30663 nodes", largest child process 13 MB, against 408 s and 3.3 GB before. Size bound lifted, 800 MB and 60 s a tool: the first Fellowship replay is ended at the memory bound (840 MB resident), the second at 60 s; 65.8 s in all, largest process 878 MB; inconclusive, no alarm, no process left over |
| 3. `make test-compare` | `Makefile`, README | the same command line as the target (`last-compare.txt`, `compare-counts.log`) | the ten, no mismatch log: 578,407 commands and 8,646 environments the same, 901,034 texts read alike and 32 refused by both, 15,009 type checks accepted by both and 4 refused by both. (My run had no command-line tool built yet, so 98 tests that need it were skipped; the default suite run again with the tool: 6,189 passed and the ten, as the note has it.) |
| 4. A missing kernel module | `wrap/backends/kernel.py`, the test | `acdc --script` with an import of `aida_kernel` that raises (`absent.py`), on the default and with `--backend fellowship` | default: one line naming `make kernel` and `--backend fellowship`, exit 1. With `--backend fellowship` the script runs to its end without the module, so the message's advice works |
| 5. The header; the sentence on imports | `wrap/kernel_env.py`; the note | — | the header says what is the case; the note corrects the packet's sentence |
| 6. `tasks.org` | the entry of `aida-kernel-cutover` | — | DONE with its evidence; the merge and the open questions left to the author |

The same ten tests fail in my runs and in the note's (the pinned negation wrapper).

Not rerun: `make test-fellowship` (the note: the ten, 148 s). A third probe of mine, the
missing module through the service, failed on my own wrong call and is dropped; the message is
raised where the kernel backend is made, so every way into it gets the message, but I have
not seen the service print it. The default suite's second run was started by hand after
`recheck.sh`.

## Remarks, none a condition

1. **The memory bound is on resident memory, sampled twice a second.** A tool is ended a
   little past it (5 to 7 % in the two measurements). Resident memory does not count what
   macOS has compressed or swapped out, so on a machine already short of memory a tool can
   hold more than the bound says. The time bound and the size bound still end it.
2. **What a term under the size bound can cost at most on the defaults**: each tool up to
   300 s (two Fellowship replays, Rocq, Vampire), so about a quarter of an hour of background
   work at low priority, each within a tenth of the machine's memory. That follows from the
   defaults; I did not measure such a term. `ACDC_AUDIT_TIMEOUT` shortens it.
3. **The benchmark term is just past the size bound** (30,663 against 30,000, by the reader's
   count; the wrapper's tree of the same term has 44,969 nodes). So on the defaults no term
   of that size or larger is checked by Fellowship or Rocq; Vampire still speaks. The log
   says so for each such term.
4. **Whose defaults.** The note records a tenth of the memory, 30,000 nodes and 300 s as the
   author's decision, given to the implementer directly. I have asked the author to confirm
   it to me before I enter it in PLAN §15 as theirs.

## For the author

The gate is passed. What remains is yours: the merge of `kernel-rewrite` into `main` (first
commit or stash the uncommitted `tasks.org` change in `main`'s working tree), the nine open
differences, the ten failing tests, and the proposals and questions of packet §10 and §11.
