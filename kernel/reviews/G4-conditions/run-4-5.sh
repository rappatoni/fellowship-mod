#!/bin/zsh -l
# G4 conditions 4 and 5: the reviewer's parser_fuzz.py and module_checks.py, unchanged, on the clean build
cd ~/Work/Uni/fellowship-mod-kernel
export ACDC_FSP=$PWD/wrap/fellowship/fsp
.venv/bin/python kernel/reviews/G4-review-checks/module_checks.py > bench-out/g4c/module_checks.log 2>&1
echo "module_checks exit $?" >> bench-out/g4c/module_checks.log
.venv/bin/python kernel/reviews/G4-review-checks/parser_fuzz.py bench-out/g4c/parser-grammar.jsonl --source grammar --seconds 480 --jobs 8 > bench-out/g4c/parser-grammar.log 2>&1
.venv/bin/python kernel/reviews/G4-review-checks/parser_fuzz.py bench-out/g4c/parser-short.jsonl --source short --length 4 --jobs 8 > bench-out/g4c/parser-short.log 2>&1
echo done > bench-out/g4c/run-4-5.done
