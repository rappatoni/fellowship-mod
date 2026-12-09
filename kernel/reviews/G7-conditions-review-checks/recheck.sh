#!/bin/zsh
# G7 conditions, the reviewer's recheck on a fresh archive of 08cac2f (Mac Mini).
C=/tmp/g7c-fable; cd $C
I=$HOME/Work/Uni/fellowship-mod-kernel; V=$I/.venv; L=$C/logs
export PATH=$HOME/.cargo/bin:/opt/homebrew/bin:$PATH
unset ACDC_BACKEND ACDC_PARSER ACDC_TYPECHECK_ROUTE ACDC_AUDIT_MEMORY_MB ACDC_AUDIT_MAX_NODES ACDC_AUDIT_TIMEOUT
cp $I/wrap/fellowship/fsp wrap/fellowship/fsp
export ACDC_FSP=$C/wrap/fellowship/fsp
ln -sfn $V .venv
git init -q . && git add -A . > /dev/null 2>&1 && git -c user.name=review -c user.email=review@localhost commit -qm archive > /dev/null 2>&1
( $V/bin/python kernel/tools/reference.py 2>&1 | tail -1
  cd kernel && cargo test -q --workspace 2>&1 | grep -E "test result|FAILED|panicked" | sort | uniq -c
  cd crates/aida-kernel-py && PYO3_PYTHON=$V/bin/python $V/bin/maturin build --release -q -o $C/wheel 2>&1 | tail -1
  mkdir -p $C/site && cd $C/site && unzip -q -o ../wheel/*.whl ) > $L/build-test.log 2>&1
export PYTHONPATH=$C/site:$C
# 1. the tests of the conditions, and the audit's other tests
$V/bin/pytest -q -p no:cacheprovider tests/test_audit_process.py tests/test_audit_kernel.py tests/test_kernel_module_missing.py $(ls tests/test_audit*.py) 2>&1 | tail -3 > $L/focused.log
# 2. the benchmark term's audit: on the defaults; then with the size bound lifted and the bounds an 8 GB machine gets (800 MB), 60 s a tool
( echo "== defaults"; $V/bin/python $L/audit_big.py
  echo "== ACDC_AUDIT_MAX_NODES=100000 ACDC_AUDIT_MEMORY_MB=800 ACDC_AUDIT_TIMEOUT=60"
  ACDC_AUDIT_MAX_NODES=100000 ACDC_AUDIT_MEMORY_MB=800 ACDC_AUDIT_TIMEOUT=60 $V/bin/python $L/audit_big.py
  echo "== processes of mine left over:"; ps -A -o pid=,pgid=,etime=,command= | grep -E "g7c-fable|vampire|rocq" | grep -v grep ) > $L/audit-big.log 2>&1
# 3. the kernel's module really absent (an import that raises), not None in sys.modules
$V/bin/python $L/absent.py kernel > $L/absent-kernel.log 2>&1; echo "exit $?" >> $L/absent-kernel.log
$V/bin/python $L/absent.py fellowship > $L/absent-fellowship.log 2>&1; echo "exit $?" >> $L/absent-fellowship.log
# 4. the suite on the defaults, and the full comparison as the new make target runs it
$V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/suite-default.log 2>&1
ACDC_BACKEND=shadow ACDC_PARSER=shadow ACDC_TYPECHECK_ROUTE=shadow ACDC_SHADOW_LOG=$L/mismatch-compare.jsonl ACDC_SHADOW_STATS=$L/stats-compare.jsonl \
  $V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/suite-compare.log 2>&1
for f in default compare; do tail -1 $L/suite-$f.log > $L/last-$f.txt; grep -E "^(FAILED|ERROR)" $L/suite-$f.log | sed "s/ - .*//" | sort > $L/failed-$f.txt; done
ls $L/mismatch-compare.jsonl > $L/mismatch-exists.txt 2>&1
date > $L/done
