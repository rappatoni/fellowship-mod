#!/bin/zsh
# After the merge of main (8a4b09d): build, then the whole suite with the slow tests on the
# three backends, each with its own mismatch log and comparison counts.
cd ~/Work/Uni/fellowship-mod-kernel
export PATH=$HOME/.cargo/bin:$PATH ACDC_FSP=$PWD/wrap/fellowship/fsp
O=$PWD/bench-out/g6-merge
rm -rf $O && mkdir -p $O
.venv/bin/python kernel/tools/reference.py > $O/pin.log 2>&1
make kernel > $O/make-kernel.log 2>&1
make kernel-check > $O/kernel-check.log 2>&1; echo "kernel-check exit $?" >> $O/kernel-check.log
for b in fellowship kernel shadow; do
  ACDC_BACKEND=$b ACDC_SHADOW_LOG=$O/mismatch-$b.jsonl ACDC_SHADOW_STATS=$O/stats-$b.jsonl \
    .venv/bin/pytest -q -n auto -p no:cacheprovider -m "slow or not slow" tests > $O/suite-$b.log 2>&1
  tail -1 $O/suite-$b.log > $O/suite-$b-last-line.txt
  grep -E "^(FAILED|ERROR)" $O/suite-$b.log | sed "s/ - .*//" | sort > $O/failed-$b.txt
done
ls $O/mismatch-*.jsonl > $O/mismatch-files.txt 2>&1
echo done > $O/done
