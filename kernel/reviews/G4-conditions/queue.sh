#!/bin/zsh -l
# G4 conditions 2, 3, 6: evidence runs on the clean build, one after another
cd ~/Work/Uni/fellowship-mod-kernel
export ACDC_FSP=$PWD/wrap/fellowship/fsp PATH=$HOME/.cargo/bin:$PATH
O=bench-out/g4c
while [ ! -e $O/run-4-5.done ]; do sleep 10; done
echo "sweep start $(date)" >> $O/queue.log
.venv/bin/python kernel/tools/typecheck_sweep.py $O/typecheck-sweep.jsonl --jobs 8 > $O/typecheck-sweep.log 2>&1
echo "wrong module start $(date)" >> $O/queue.log
.venv/bin/python kernel/tools/wrong_module.py "lj-keeps-conclusions-in-t*e" bench-out/g4c-wrong-lj > $O/wrong-lj-build.log 2>&1
PYTHONPATH=$PWD/bench-out/g4c-wrong-lj/site .venv/bin/python kernel/tools/route_mutants.py $O/rm-wrong-lj.jsonl --jobs 8 --statements 0 --lk-in-lj > $O/rm-wrong-lj.log 2>&1
echo "route_mutants start $(date)" >> $O/queue.log
.venv/bin/python kernel/tools/route_mutants.py $O/rm-all.jsonl --jobs 8 --lk-in-lj > $O/rm-all.log 2>&1
echo "shadow suite start $(date)" >> $O/queue.log
rm -f $O/shadow-mismatches.jsonl $O/shadow-stats.jsonl
ACDC_PARSER=shadow ACDC_TYPECHECK_ROUTE=shadow ACDC_SHADOW_LOG=$O/shadow-mismatches.jsonl ACDC_SHADOW_STATS=$O/shadow-stats.jsonl .venv/bin/pytest -q -n auto -p no:cacheprovider -m "slow or not slow" tests > $O/shadow-suite.log 2>&1
if [ -e $O/shadow-mismatches.jsonl ]; then echo "mismatch log EXISTS: $(wc -l < $O/shadow-mismatches.jsonl) line(s)" >> $O/queue.log; else echo "no mismatch log" >> $O/queue.log; fi
echo "done $(date)" >> $O/queue.log
