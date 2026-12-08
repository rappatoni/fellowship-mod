#!/bin/zsh
# M9: the final benchmarks (kernel/PLAN.md section 8), five runs each, at the cut-over commit.
cd ~/Work/Uni/fellowship-mod-kernel
export PATH=$HOME/.cargo/bin:$PATH ACDC_FSP=$PWD/wrap/fellowship/fsp ACDC_AUDIT=off
unset ACDC_BACKEND ACDC_PARSER ACDC_TYPECHECK_ROUTE
O=$PWD/bench-out/m9/final-bench
rm -rf $O && mkdir -p $O
git_rev() { cat .git-rev 2>/dev/null || echo unknown; }
.venv/bin/python kernel/tools/reference.py > $O/pin.log 2>&1
load() { echo "$(date '+%F %T') $1 $(uptime | sed 's/.*load averages*: //')" >> $O/load.log; }
load start
.venv/bin/python bench/kernel-2026-12/m7_bench.py $O/m7-steps.jsonl --runs 5 > $O/m7.out 2>&1; echo "m7:$?" >> $O/exits.log
load m7-done
.venv/bin/python bench/kernel-2026-12/m5_bench.py $O/m5.jsonl --runs 5 > $O/m5.out 2>&1; echo "m5:$?" >> $O/exits.log
load m5-done
.venv/bin/python bench/kernel-2026-12/m6_bench.py $O/m6.jsonl --runs 5 > $O/m6.out 2>&1; echo "m6:$?" >> $O/exits.log
load m6-done
.venv/bin/python bench/kernel-2026-12/m9_tree_bench.py $O/tree.jsonl --ks 5 6 7 --runs 5 > $O/tree.out 2>&1; echo "tree:$?" >> $O/exits.log
load tree-done
for run in 1 2 3 4 5; do
  for target in test test-fellowship; do
    start=$(python3 -c 'import time; print(time.time())')
    make -o install $target > $O/suite-$target-$run.log 2>&1
    code=$?
    end=$(python3 -c 'import time; print(time.time())')
    echo "{\"run\": $run, \"target\": \"$target\", \"exit\": $code, \"seconds\": $(python3 -c "print(round($end-$start,1))"), \"last\": \"$(tail -1 $O/suite-$target-$run.log | tr -d '"')\"}" >> $O/suite-times.jsonl
  done
  load suite-run-$run
done
echo done > $O/done
