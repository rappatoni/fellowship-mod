Plan item 34 (d), task aida-kernel-session-settings: backend, parser and type-check route are
settings of a session (setup_prover(backend=, parser=, typecheck_route=), acdc's options; the
environment variables give the defaults).  Mac Mini, 2026-12-08.

run.zsh                  the whole suite with the slow tests on the three backends, then the sweep
pin.log                  the pinned Fellowship build on the Mini
suite-*-last-line.txt    10 failed, 6,181 passed on each backend (the ten of G6; failed-*.txt), with
                         tests/test_session_settings.py: a fellowship and a kernel session side by
                         side in one process, interleaved command by command, the same answers and
                         terms; the parser and the type-check route chosen per session
script-sweep.log         335/335 scripts the same under both backends; no shadow mismatch log
