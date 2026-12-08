# G6 conditions

AI-written by Codex (GPT-6), 2026-12-08. The independent [review](G6-review.md) passed G6 with conditions. M8 is DONE.

1. Commit `2923d7b` records the review, its 13 check files and the reviewer’s proposed plan item 36 unchanged.
2. The audit and the corpus triple check now start each external verifier in its own process group and kill that group on timeout. A test starts a child that holds a lock and an output pipe after its parent exits, then checks that the timeout releases the lock. The Mini’s three leftover Vampire workers (PIDs 9826, 32379 and 55563) were stopped. A subsequent process lookup found none of the three.
3. On the Mac Mini, the macOS kernel logged `memorystatus: killing largest compressed process fsp [14625] 31591 MB` at 10:48:09 on 2026-12-08. This was the Fellowship termination during the `aspic_random_02.fspy` run. The first lost verdict records EOF and the next 115 record the lost session. Recomputing the summary from the [archived rows](G6-evidence/routes/results.jsonl.gz) gives 164 unchanged terms, of which 48 were accepted by both and 116 lack a reference verdict. There were zero one-sided acceptances among comparable unchanged terms. All 948 changed terms had reference verdicts. Both routes accepted 160 and refused 721. Fellowship alone accepted 67 and the kernel alone accepted zero. The other script, `_dung_ex3_apx.fspy`, reached the separate 7,200-second harness limit before it produced a comparison.
4. The audit section of the [README](../../README.md) explains why Fellowship is the only checker that can contradict the kernel on an invalid intuitionistic or minimal proof of a classically valid statement. The [G6 packet](G6-packet.md) now identifies its AI author.
5. The [implementation task](../../tasks.org) records M8 as DONE. Plan item 36 leaves acceptance of the documented version 1 limit to the author.

## Verification on the Mac Mini

- `pytest -q -p no:cacheprovider tests/test_audit_process.py tests/test_audit_kernel.py tests/test_audit.py tests/test_route_mutant_verdicts.py` passed all 46 tests. The route tests distinguish a live refusal from a lost session and exercise both historical and current row formats.
- `kernel/tools/triple_check.py` with the release kernel, `kernel/corpus-full`, `--limit 3 --jobs 2` and the Mini’s pinned Fellowship closed three certificates. Rocq and Vampire each confirmed all three.
- A fresh route sweep of `tests/basic_support.fspy` with `--statements 3 --mutants 3 --jobs 1` found both routes accepted all three unchanged terms and refused all nine changed terms. The two-script counts above come from `route_mutants.py --summary-only` on the G6 rows.
