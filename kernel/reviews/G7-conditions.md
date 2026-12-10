# G7 conditions

AI-written by Claude Opus 5.5 (the implementing session), 2026-12-09. The [review](G7-review.md)
passed G7 with conditions. Machine: the Mac Mini, pinned Fellowship `24d0a5ae…`, the module and
CLI rebuilt (`make kernel`, `make kernel-check`: exit 0). Evidence: `G7-conditions/`.

1. **The review** and its 35 check files are committed unchanged (`2c59523`).

2. **The audit bounds its cost.** Defaults decided by the author on 2026-12-09: a tenth of the
   machine's memory, 30,000 nodes, 300 s per tool.
   - Memory: `wrap/audit/process.py` samples the resident memory of the tool's whole process
     group twice a second and ends the group past `ACDC_AUDIT_MEMORY_MB` (default a tenth of the
     machine's memory: 1,638 MB on the Mini, about 800 MB on an 8 GB MacBook), returning "too
     large: past the memory bound of N MB". Time: `ACDC_AUDIT_TIMEOUT` was already the bound for
     each tool, 300 s by default, as decided.
   - Size: `ACDC_AUDIT_MAX_NODES` (default 30,000) bounds the certificates the Fellowship check
     takes on (the original replay, and the closed term's replay, which writes the Rocq file),
     counted by the new `aida_kernel.term_size` (`aida-elab/src/cert.rs`: the term's nodes as the
     reader reads it, unchecked; a Rust test). Past it both are "not checked: too large: N nodes";
     the closing and Vampire still run, within their bounds.
   - Either bound makes the part inconclusive with its reason, never an alarm. Tests:
     `tests/test_audit_process.py` (a grandchild holding 300 MB is stopped at a 100 MB bound; the
     default is a tenth of the machine), `tests/test_audit_kernel.py` (the size counted; past the
     bound the Fellowship check and Rocq are not run, the verdict inconclusive for an accepted and
     for a refused certificate, also for a term Fellowship would refuse; the default 30,000).
     With the audit's other tests: 51 passed (`focused.log`).
   - **The benchmark term measured again** with the reviewer's `audit_big.py` (`audit-big.log`,
     `audit-big-parts.txt`). On the defaults: 0.2 s, inconclusive, "too large: 30663 nodes" (the
     reader counts 30,663 nodes where the wrapper's tree of the sent term has 44,969); the
     closing succeeds and Vampire confirms. With the size bound lifted
     (`ACDC_AUDIT_MAX_NODES=100000`): the original replay is stopped at the memory bound (1,674 MB
     resident against 1,638), the closed term's replay at 300 s; 315.6 s in all, inconclusive.
     The largest child reached 1,751 MB: sampling twice a second lets a fast-growing process pass
     the bound by a little (here 7 %) before it is ended. Against the review's 408 s and 3.3 GB.

3. **`make test-compare`**: every test, the slow ones included, with `ACDC_BACKEND`,
   `ACDC_PARSER` and `ACDC_TYPECHECK_ROUTE` on `shadow`; named in the README beside `make
   test-fellowship`, which also says that `ACDC_BACKEND=shadow` alone compares the commands only.
   Run for this note (`run.zsh`): 6,189 passed, 163 skipped, 4 xfailed and the ten failed; no
   mismatch log. Compared (`stats-compare.jsonl`): 578,459 command replies and 8,701
   environments the same; 900,911 texts read alike by Lark and the kernel's reader, 32 refused
   by both; 15,023 type checks accepted on both routes, 4 refused by both (`Not_trivial` on
   each). The suite on the defaults and on the Fellowship route after these changes: 6,189
   passed and the ten on each (`suite-*-last-line.txt`, `failed-*.txt`).

4. **Without the kernel's module** the kernel backend raises "the kernel's module aida_kernel is
   not installed: build it with `make kernel` (it needs Rust: https://rustup.rs), or use the
   Fellowship route: acdc --backend fellowship (with fsp and the extra `fellowship`)", and `acdc`
   prints it and exits (`wrap/backends/kernel.py`). Tests: `tests/test_kernel_module_missing.py`,
   for the backend and for `acdc`.

5. **`wrap/kernel_env.py`'s header** now says what is the case: the kernel is the default and
   executes the commands; `fellowship` is the old route whole; under `shadow` the environments are
   compared. **The packet's sentence on imports** (§2, "imported only on the Fellowship route") is
   wrong when the extra is installed, as the review found: then `lark`, `pexpect` and
   `wrap.backends.fellowship` are imported at start-up on the kernel route too, nothing of theirs
   is used and no Fellowship process is started. What holds: without the extra they are not
   needed (the installation check of the packet). I left the imports as they are: the Lark
   transformer is a class defined when `core/ac/syntax.py` is imported.

6. `tasks.org`: M9 (`aida-kernel-cutover`) DONE with this note's evidence; the proposals of packet
   §11 and the open questions of §10 stay the author's.

The review's finding 6 (the Fellowship route's slower suite came with the merge of `main`, not
with M9) answers what the packet left unexplained; I have nothing to add to it.

Nothing is pushed or merged; the merge into `main` is the author's decision.
