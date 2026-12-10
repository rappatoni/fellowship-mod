Plan item 34 (c), task aida-kernel-proof-term-tree: the kernel backend hands the wrapper the term
it holds as the wrapper's tree (Session.term_tree(), aida-elab/src/tree.rs), and Argument reads
no printed term on the path of a step.  Mac Mini, 2026-12-08.

kernel-check.log        make kernel-check (clippy -D warnings, cargo test with the Rust test
                        the_tree_is_the_reading_of_the_printed_term, release CLI): exit 0
replay-703.out          kernel/tools/replay_engine.py --trees on kernel/corpus/traces:
                        3,470 trees the same as the reading of the printed term, 227 states with no
                        proof shown (?1 after qed), 47 terms neither reads (/\, \/: D-09); 0 differ
replay-full.out         the same on kernel/corpus-full/traces (18,067 traces): 301,268 the same,
                        2,118 no proof shown, 47 unread by both, 0 differ; the steps as in M7
replay-full.jsonl.gz    per trace
run.zsh, run2.zsh       the runs (run.zsh was stopped after its corpus replay: its kernel suite ran
                        without the release CLI, 98 binding tests skipped; run2.zsh reran the suites
                        after make kernel-check)
suite-*-last-line.txt   the whole suite with the slow tests: 10 failed, 6,177 passed on each backend
                        (the ten of G6; failed-*.txt), under kernel with the conftest guard that fails
                        a test reading a printed term on the path of a step; no shadow mismatch log
script-sweep.log        335/335 scripts the same under both backends
tree-bench.jsonl        bench/kernel-2026-12/m9_tree_bench.py --ks 5 6 7 --runs 5: the doubled-chain
                        document checked under kernel, tree against printed (the tree withheld), the
                        same terms (kernel_tree.shape) in every run; load average 3-5 (the demonstrator)
