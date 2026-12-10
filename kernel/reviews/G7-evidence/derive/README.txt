Plan item 34 (b), task aida-kernel-debate-derived-env: a debate's session under the kernel
backend starts from the environment derived from its parent's (Env.derive), sending only the
declarations the parent's environment does not hold.  Mac Mini, 2026-12-08.

kernel-check.log          make kernel-check with the Rust part (Env.derive, Kernel.session(env)): exit 0
run.zsh                   the whole suite with the slow tests on the three backends, then the script sweep
suite/pin.log             the pinned Fellowship build on the Mini
suite/suite-*-last-line   fellowship, shadow: 10 failed, 6171 passed (the ten of G6)
                          kernel: 11 failed in the first run, the 11th in tests/test_prefix.py: a spec whose
                          declarations were extended by hand lost them on the derived path; mended (the
                          commands sent are the spec's declarations not covered by the parent's selection)
suite/suite-kernel-2-*    kernel after the mend: 10 failed, 6171 passed; failed-kernel-2.txt = failed-fellowship.txt
suite/script-sweep.log    335/335 scripts the same under both backends
                          no shadow mismatch log was written (no mismatch-*.jsonl)
focused-*.log             tests/test_debate_session.py, test_registered_debate.py, test_prefix.py after the mend,
                          on each backend: 58 passed
