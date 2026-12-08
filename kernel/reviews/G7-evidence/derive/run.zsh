#!/bin/zsh
# M9, the debate-derived environment: the whole suite with the slow tests on the three
# backends, each with its own mismatch log and counts, then the script sweep.
cd ~/Work/Uni/fellowship-mod-kernel
export PATH=$HOME/.cargo/bin:$PATH ACDC_FSP=$PWD/wrap/fellowship/fsp
O=$PWD/bench-out/m9/derive/suite
rm -rf $O && mkdir -p $O
.venv/bin/python kernel/tools/reference.py > $O/pin.log 2>&1
for b in fellowship kernel shadow; do
  ACDC_BACKEND=$b ACDC_SHADOW_LOG=$O/mismatch-$b.jsonl ACDC_SHADOW_STATS=$O/stats-$b.jsonl \
    .venv/bin/pytest -q -n auto -p no:cacheprovider -m "slow or not slow" tests > $O/suite-$b.log 2>&1
  tail -1 $O/suite-$b.log > $O/suite-$b-last-line.txt
  grep -E "^(FAILED|ERROR)" $O/suite-$b.log | sed "s/ - .*//" | sort > $O/failed-$b.txt
done
.venv/bin/python kernel/tools/script_sweep.py $O/script-sweep.jsonl > $O/script-sweep.log 2>&1; echo "sweep:$?" >> $O/exits.log
ls $O/mismatch-*.jsonl > $O/mismatch-files.txt 2>&1
echo done > $O/done
