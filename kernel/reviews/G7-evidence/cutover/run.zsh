#!/bin/zsh
# M9 cut-over: the whole suite with the slow tests under the defaults (no switch set: the kernel,
# its parser, the direct type check), on the Fellowship route whole (ACDC_BACKEND=fellowship, as
# make test-fellowship) and under shadow; then the script sweep (the kernel route against
# the Fellowship route).
cd ~/Work/Uni/fellowship-mod-kernel
export PATH=$HOME/.cargo/bin:$PATH ACDC_FSP=$PWD/wrap/fellowship/fsp
unset ACDC_BACKEND ACDC_PARSER ACDC_TYPECHECK_ROUTE
O=$PWD/bench-out/m9/cutover/suite
rm -rf $O && mkdir -p $O
.venv/bin/python kernel/tools/reference.py > $O/pin.log 2>&1
for b in default fellowship shadow; do
  if [ $b = default ]; then unset ACDC_BACKEND; else export ACDC_BACKEND=$b; fi
  ACDC_SHADOW_LOG=$O/mismatch-$b.jsonl ACDC_SHADOW_STATS=$O/stats-$b.jsonl \
    .venv/bin/pytest -q -n auto -p no:cacheprovider -m "slow or not slow" tests > $O/suite-$b.log 2>&1
  tail -1 $O/suite-$b.log > $O/suite-$b-last-line.txt
  grep -E "^(FAILED|ERROR)" $O/suite-$b.log | sed "s/ - .*//" | sort > $O/failed-$b.txt
done
unset ACDC_BACKEND
.venv/bin/python kernel/tools/script_sweep.py $O/script-sweep.jsonl > $O/script-sweep.log 2>&1; echo "sweep:$?" >> $O/exits.log
echo done > $O/done
