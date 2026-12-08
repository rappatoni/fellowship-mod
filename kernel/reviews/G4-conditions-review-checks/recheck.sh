#!/bin/zsh
# Reviewer's short recheck of the G4 conditions on a fresh archive of the note's commit.
cd /tmp/g4c-fable
V=$HOME/Work/Uni/fellowship-mod-kernel/.venv
export PATH=$HOME/.cargo/bin:$PATH ACDC_FSP=$HOME/Work/Uni/fellowship-mod-kernel/wrap/fellowship/fsp
mkdir -p logs
( cd kernel && cargo build --release -q 2>&1 | tail -2 && cargo test -q 2>&1 | grep -E "test result|FAILED|failed" | sort | uniq -c ) > logs/build-test.log 2>&1
( cd kernel/crates/aida-kernel-py && PYO3_PYTHON=$V/bin/python $V/bin/maturin build --release -q -o /tmp/g4c-fable/wheel 2>&1 | tail -1 ) >> logs/build-test.log 2>&1
mkdir -p site && (cd site && unzip -q -o ../wheel/*.whl)
export PYTHONPATH=/tmp/g4c-fable/site:/tmp/g4c-fable
kernel/target/release/aida-kernel check kernel/tests/adversarial/terms/*.cert > logs/adversarial.log 2>&1; echo "exit $?" >> logs/adversarial.log
C=kernel/reviews/G4-review-checks
for only in "A - A" "f a a" "P a a" "arguments in the statement" "lock" "threads"; do $V/bin/python $C/module_checks.py --only "$only"; done > logs/module.log 2>&1
$V/bin/python $C/parser_fuzz.py logs/parser-grammar.jsonl --source grammar --seconds 150 --jobs 8 > logs/parser-grammar.log 2>&1
ls *.fspy lib/*.fspy tests/*.fspy tests/*/*.fspy eval/*/*.fspy 2>/dev/null | awk 'NR%5==0' > logs/scripts.txt; echo lib/fol.fspy >> logs/scripts.txt; echo tests/discourse/beat_lattice.fspy >> logs/scripts.txt
$V/bin/python $C/route_mutants.py logs/rm.jsonl --jobs 8 --statements 10 --mutants 36 --timeout 600 --scripts $(cat logs/scripts.txt) > logs/rm.log 2>&1
$V/bin/python $C/sites_summary.py logs/rm.jsonl > logs/rm-summary.log 2>&1
$V/bin/python $C/mutants_summary.py logs/rm.jsonl >> logs/rm-summary.log 2>&1
date > logs/done
