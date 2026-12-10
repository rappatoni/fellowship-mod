M9, the cut-over (task aida-kernel-cutover).  Mac Mini, 2026-12-08.

probe-defaults-failed.txt   before the defaults changed, the whole suite with the future defaults set
                            by hand (ACDC_BACKEND=kernel ACDC_PARSER=kernel ACDC_TYPECHECK_ROUTE=direct):
                            18 failed, the ten of G6 and eight more, each mended in the cut-over commit:
                            - test_extract (2) and test_roundtrip (4): a debate session started from the
                              derived environment (plan item 34 b) listed its declarations by name, so the
                              direct type check's certificate declared Bird : iota -> bool before iota;
                              the session now lists them in the parent's order, as replaying them did
                              (wrap/kernel_env.derive(order=); a test in tests/test_debate_session.py)
                            - test_pipeline_logging: expected the replay's artifact ("what Fellowship
                              rebuilt"); on the direct route the check's answer is "what the kernel
                              reports", which the test now expects there
                            - test_site_names TestGrammar: tests the reference grammar's own messages
                              (Lark's token REFNAME); it runs on Lark, as before the cut-over
run.zsh                     the whole suite with the slow tests under the defaults (no switch set), on the
                            Fellowship route whole (ACDC_BACKEND=fellowship, what make test-fellowship
                            runs) and under shadow, then the script sweep
suite/suite-*-last-line     10 failed, 6,182 passed on each (failed-*.txt: the ten of G6); default 37 s,
                            fellowship 150 s, shadow 159 s (pytest -n auto); no shadow mismatch log
suite/script-sweep.log      335/335 scripts the same on the kernel route and the Fellowship route
install/                    install-check.zsh: wheels of this checkout (acdc; aida_kernel by maturin) into
                            a fresh venv, offline; run outside the checkout with no fsp on PATH and
                            ACDC_FSP unset.  pip-list.txt: acdc, aida-kernel, pip only.  environment.log:
                            no fsp, no pexpect, no lark.  A script and a debate script run on the kernel
                            (script-*.log), a service check is ok (service.log), and
                            acdc --backend fellowship is refused naming what to build (exit 1).
                            The clean refusal message (wrap/cli.py) was added after the suite runs.
minicourse-passages.txt     the minicourse passages that mention Fellowship, for the author
