#!/bin/zsh
# G7 packet, after the final benchmarks: the two scripts on the kernel route; the ten failing
# tests with their reasons (one line each).
cd ~/Work/Uni/fellowship-mod-kernel
export PATH=$HOME/.cargo/bin:$PATH ACDC_FSP=$PWD/wrap/fellowship/fsp
unset ACDC_BACKEND ACDC_PARSER ACDC_TYPECHECK_ROUTE
O=$PWD/bench-out/m9/after
rm -rf $O && mkdir -p $O
.venv/bin/pytest -q -p no:cacheprovider --tb=line $(cut -d" " -f2 bench-out/m9/cutover/suite/failed-default.txt) > $O/ten-failures.log 2>&1
ACDC_BACKEND=fellowship .venv/bin/pytest -q -p no:cacheprovider --tb=line $(cut -d" " -f2 bench-out/m9/cutover/suite/failed-default.txt) > $O/ten-failures-fellowship.log 2>&1
.venv/bin/python bench-out/m9/after.py $O/two-scripts.jsonl > $O/two-scripts.out 2>&1
echo done > $O/done
