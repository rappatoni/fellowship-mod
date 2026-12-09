#!/bin/zsh
# G7 conditions: make test-compare (all three switches on shadow), then the suite on the
# defaults and on the Fellowship route, with the slow tests.
cd ~/Work/Uni/fellowship-mod-kernel
export PATH=$HOME/.cargo/bin:$PATH
unset ACDC_BACKEND ACDC_PARSER ACDC_TYPECHECK_ROUTE
O=$PWD/bench-out/m9/g7c
.venv/bin/python kernel/tools/reference.py > $O/pin.log 2>&1
ACDC_SHADOW_LOG=$O/mismatch-compare.jsonl ACDC_SHADOW_STATS=$O/stats-compare.jsonl make -o install test-compare > $O/test-compare.log 2>&1; echo "test-compare:$?" > $O/exits.log
export ACDC_FSP=$PWD/wrap/fellowship/fsp
.venv/bin/pytest -q -n auto -p no:cacheprovider -m "slow or not slow" tests > $O/suite-default.log 2>&1; echo "default:$?" >> $O/exits.log
ACDC_BACKEND=fellowship .venv/bin/pytest -q -n auto -p no:cacheprovider -m "slow or not slow" tests > $O/suite-fellowship.log 2>&1; echo "fellowship:$?" >> $O/exits.log
for f in test-compare suite-default suite-fellowship; do
  grep -E "passed|failed" $O/$f.log | tail -1 > $O/$f-last-line.txt
  grep -E "^(FAILED|ERROR)" $O/$f.log | sed "s/ - .*//" | sort > $O/failed-$f.txt
done
echo done > $O/done
