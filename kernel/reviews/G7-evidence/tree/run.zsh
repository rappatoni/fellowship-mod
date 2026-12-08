#!/bin/zsh
# M9, plan item 34 c (proof-term-tree): the full corpus with the tree comparison, then the whole
# suite with the slow tests on the three backends (under kernel the conftest guard fails a test
# that reads a printed term on the path of a step), then the script sweep.
cd ~/Work/Uni/fellowship-mod-kernel
export PATH=$HOME/.cargo/bin:$PATH ACDC_FSP=$PWD/wrap/fellowship/fsp
O=$PWD/bench-out/m9/tree
.venv/bin/python kernel/tools/replay_engine.py kernel/corpus-full/traces --trees --out $O/replay-full.jsonl > $O/replay-full.out 2>&1; echo "replay:$?" > $O/exits.log
for b in kernel fellowship shadow; do
  ACDC_BACKEND=$b ACDC_SHADOW_LOG=$O/mismatch-$b.jsonl ACDC_SHADOW_STATS=$O/stats-$b.jsonl \
    .venv/bin/pytest -q -n auto -p no:cacheprovider -m "slow or not slow" tests > $O/suite-$b.log 2>&1
  tail -1 $O/suite-$b.log > $O/suite-$b-last-line.txt
  grep -E "^(FAILED|ERROR)" $O/suite-$b.log | sed "s/ - .*//" | sort > $O/failed-$b.txt
done
.venv/bin/python kernel/tools/script_sweep.py $O/script-sweep.jsonl > $O/script-sweep.log 2>&1; echo "sweep:$?" >> $O/exits.log
echo done > $O/done
