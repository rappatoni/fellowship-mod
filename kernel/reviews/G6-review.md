# Review of gate G6 (M8: the audit of the kernel's verdicts)

AI-written (Claude Fable 5.2, the reviewing session), 2026-12-08. Packet: `G6-packet.md` at
`5437948`; range `113b073..5437948`. Kept short at the author's request. My scripts and logs
are in `G6-review-checks/`; everything was run on the Mac Mini on a fresh archive of
`5437948` with the Mini's pinned Fellowship (`24d0a5ae…`).

## Verdict: PASS WITH CONDITIONS

The audit does what the gate asks: each of the three wrong kernels of PLAN §9 raises an
alarm, a session is not held up, a missing tool is logged and nothing else happens, and the
public body of an alarm carries no statement text. The conditions are small: leftover
processes after a time-out, and three things to be written down.

## What I did, and what I did not

| Duty (PLAN §9 G6; items 26, 33) | Done | Result |
|---|---|---|
| Three wrong kernels are caught | read the three patches of `G6-evidence/mutants/build.py` (they are the three of §9), ran the packet's script with my own build as the control (`three-summary.log`) | each control refuses its witness with no mismatch; each wrong kernel accepts it, the shadow type check records one mismatch, the worker writes an alarm. Fresh-variable check and leaf comparison: Fellowship and Vampire (counter-model) both speak. `lj`: Fellowship alone (finding 1) |
| The audit through a session's own path | the packet's script calls the audit by hand, so I ran a session on the kernel backend with the audit on, a wrong engine and a wrong checker together, proving `A -> B` by `elim x. axiom x. qed.` (`audit_path.py`, `path-wrong.log`) | the wrong theorem is stored, `qed` returns in 2.6 ms, the alarm is there within a second (Fellowship refuses, Vampire finds a counter-model), and the next look for alarms prints the warning with the report's path |
| A missing tool is not fatal | the same session with a right theorem, Rocq and Vampire off `PATH` (`path-right.log`); with them on `PATH` (`path-right-tools.log`) | "inconclusive: rocq missing; vampire missing", Fellowship confirmed, no alarm; with the tools: agree, all three confirm |
| The audit never holds a session up | the packet's stall test (read, and run with the 43 audit tests: all pass); the cost of `qed` measured (`qed-cost.log`, 300 theorems, three runs) | `qed` 53 µs with the audit off, 105–115 µs with it on at the default rate; 5 of 300 selected, as 1 in 50 predicts |
| Public body without statement text (item 33) | read every value that can enter it (`wrap/audit/kernel.py`, `_public` and the `parts`); my alarm's body | fixed words, hashes and tool versions only; the certificate stays in the local report |
| Item 26 (a)–(d) | read `rocq_unsupported`, the closing and the Vampire part | as asked: what Rocq does not check is decided from the certificate before export; contradicting axioms give "no information"; a closing in full logic is logged; Vampire's yes is called a necessary condition |
| The suite after the merge and M8 | whole suite, both backends compared | the same ten failing tests as the packet; 576,794 commands and 8,649 environments the same; no mismatch log |
| Fellowship changed only in the exporter (decision 4, item 32 d) | the diff's files | `interpreter.ml`, `interpreter_proof_terms.ml` only; the binary I used is the new pin |

Not done, and taken from the packet: the three tools on all 18,051 accepted certificates
(Rocq confirms 18,044, the other seven are outside the export by the stated rule; Vampire
confirms 14,878 and contradicts none); the replay of the corpus on the two new Fellowship
builds; the export trial; the merge's one conflict (`Makefile`); the rerun of the two long
scripts.

## Findings

1. **A fault in `lj` is caught by Fellowship alone.** Vampire is classical and confirms
   Peirce's law; Rocq gets no file, because the file is written by Fellowship after its own
   replay, and Fellowship refuses. More generally Rocq never speaks where Fellowship refuses:
   it guards against Fellowship and the kernel being wrong together, not against the kernel
   alone. §9 asked for "the Fellowship check and one of Rocq/Vampire": met for two of the
   three faults, and for `lj` it cannot be met as the audit is built. For the author.
2. **A time-out leaves processes behind.** Three `vampire --mode casc -t 10` processes of
   the implementer's corpus runs were still there after 24 to 37 minutes
   (`leftover-vampire.log`; parent gone, no processor time). `triple_check.py` and the
   audit's `_run` both end only the process they started, not its children. On the author's
   machine the worker would leave such processes after every Vampire time-out.
3. **Two scripts give little.** `aspic_random_02.fspy`: Fellowship's process ended on one
   unchanged term and the 115 after it have no reference verdict; the summary counts all 116
   as "accepted by one only". `_dung_ex3_apx.fspy`: no changed term compared in two hours.
   No term was accepted by the kernel alone.
4. **The packet does not say who wrote it.** The earlier ones carry the AI-written line.

## For the author

1. **Finding 1**: accept that in `lj` only Fellowship can contradict the kernel? I recommend
   yes, written down (plan item 36, waiting for your word). The other way is a Rocq export
   that does not go through Fellowship, which is new work.
2. **What the audit needs on your MacBook after cut-over**: Fellowship built, and Rocq and
   Vampire installed; without the two, every selected result is logged as inconclusive and
   only Fellowship checks. Public issues stay off unless you set `ACDC_AUDIT_ISSUES`.

## Conditions

Before M9's own work, reported in a short note `kernel/reviews/G6-conditions.md`:

1. Commit unchanged: this review, `G6-review-checks/`, plan item 36.
2. A time-out ends the tool's whole process group, in the audit and in `triple_check.py`,
   with a test (a child that outlives its parent). The three leftover processes on the Mini
   are ended.
3. The note says what ended Fellowship in `aspic_random_02.fspy`; terms without a reference
   verdict are counted as such by `route_mutants.py`.
4. The audit's README section states finding 1 in plain words; the packet gets its
   AI-written line.
5. `tasks.org`: M8 is `DONE` when 1 to 4 are done.

## For the G7 packet

PLAN §9 (M9, G7) and: the four deferrals of item 34, each with its evidence; the suite on
the three backends and `make test-fellowship`; an installation without `fsp`, `pexpect` and
`lark` that works on the kernel alone; the wrong engine of G5 and the three wrong kernels of
G6 once more on the final commit; the two scripts of finding 3; DIVERGENCES as a list for
the author's decisions; the open questions kept for the author (`declaration_command` on
`main`, `lib/division.fspy`, the ten failing tests by name and cause).
