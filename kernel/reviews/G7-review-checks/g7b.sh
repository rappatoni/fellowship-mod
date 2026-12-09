#!/bin/zsh
# After g7.sh: the suite with all three switches on shadow (PLAN section 13), and acdc without the kernel module.
cd /tmp/g7-fable; L=/tmp/g7-fable/logs; V=$HOME/Work/Uni/fellowship-mod-kernel/.venv
while [ ! -f $L/done ]; do /bin/sleep 15; done
export PATH=$HOME/.cargo/bin:/opt/homebrew/bin:$PATH ACDC_FSP=/tmp/g7-fable/wrap/fellowship/fsp PYTHONPATH=/tmp/g7-fable/site:/tmp/g7-fable
env ACDC_BACKEND=shadow ACDC_PARSER=shadow ACDC_TYPECHECK_ROUTE=shadow ACDC_SHADOW_LOG=$L/mismatch-all3.jsonl ACDC_SHADOW_STATS=$L/stats-all3.jsonl \
  $V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/suite-all3.log 2>&1
grep -E "^(FAILED|ERROR)" $L/suite-all3.log | sed "s/ - .*//" | sort > $L/failed-all3.txt
env ACDC_PARSER=shadow ACDC_TYPECHECK_ROUTE=shadow ACDC_SHADOW_LOG=$L/mismatch-kernel2.jsonl ACDC_SHADOW_STATS=$L/stats-kernel2.jsonl \
  $V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/suite-kernel2.log 2>&1
grep -E "^(FAILED|ERROR)" $L/suite-kernel2.log | sed "s/ - .*//" | sort > $L/failed-kernel2.txt
( cd /tmp/g7-fable && unset ACDC_BACKEND && $V/bin/python -c "
import sys
sys.modules[\"aida_kernel\"] = None
sys.argv = [\"acdc\", \"--script\", \"tests/debates.fspy\"]
from wrap.cli import main
main()" 2>&1 | tail -4; echo "exit $?" ) > $L/no-kernel-module.log 2>&1
date > $L/doneb
