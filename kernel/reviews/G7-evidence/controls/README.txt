G7 packet: the wrong engine of G5 and the three wrong kernels of G6 on the final commit.  Mac Mini,
2026-12-09.  controls.zsh ran on a fresh git archive of 98a3f7c (bench-out/m9/controls/src, the
Mini's pinned fsp copied in); every module built with maturin into a folder of its own; the
reviewers' patches applied unchanged (G5-review-checks/g5.sh, G6-evidence/mutants/build.py,
G6-review-checks/g6.sh).

logs/build-test.log            the pin, cargo build and test, the baseline module
logs/audit-tests.log           the audit's tests on the baseline: 44 passed
logs/adversarial.log           the adversarial certificates: the recorded verdicts, exit 0
logs/g5-wrong-step.log         G5's wrong engine: axiom x / moxia x accepted, qed refused by the checker
logs/g5-right-step.log         the baseline: the steps refused
logs/g5-mismatch-wrong.jsonl   the shadow suite with G5's wrong engine: 3 mismatches, the G5 reviewer's three
logs/g5-failed.txt             its failures: the ten and 2 errors (the mismatch at teardown); the third
                               mismatch is in a strict xfail (g5-suite-wrong-shadow-last-line.txt)
logs/g6-three/                 G6's three wrong kernels: each mutant accepts strict, one shadow mismatch,
                               an audit alarm (fresh, delta, equal); the baselines refuse
logs/g6-path-wrong.log         wrong engine and checker together: the theorem stored, verdict diverge,
                               one alarm, no statement text in the public body
logs/g6-path-right.log         the baseline, Rocq and Vampire off PATH: inconclusive, no alarm
logs/base-*                    the baseline shadow suite: 6,156 passed, the ten, no mismatch log (26 census
                               tests not collected: they list fixtures with git ls-files, and the archive
                               is not tracked where it was unpacked)
