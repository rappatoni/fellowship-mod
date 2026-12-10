#!/bin/zsh
# Gate G6, the reviewer's short recheck on a fresh archive of 5437948 (Mac Mini).
cd /tmp/g6-fable
V=$HOME/Work/Uni/fellowship-mod-kernel/.venv
export PATH=$HOME/.cargo/bin:/opt/homebrew/bin:$PATH
cp $HOME/Work/Uni/fellowship-mod-kernel/wrap/fellowship/fsp wrap/fellowship/fsp   # the Mini's pinned build
export ACDC_FSP=/tmp/g6-fable/wrap/fellowship/fsp
L=/tmp/g6-fable/logs
build() {  # $1: the kernel folder, $2: where the module goes
  ( cd $1/crates/aida-kernel-py && PYO3_PYTHON=$V/bin/python $V/bin/maturin build --release -q -o $2/wheel 2>&1 | tail -1 )
  mkdir -p $2/site && ( cd $2/site && unzip -q -o ../wheel/*.whl )
}
( $V/bin/python kernel/tools/reference.py 2>&1 | tail -2
  cd kernel && cargo build --release -q 2>&1 | tail -2; cargo test -q --workspace 2>&1 | grep -E "test result|FAILED|panicked" | sort | uniq -c ) > $L/build-test.log 2>&1
build /tmp/g6-fable/kernel /tmp/g6-fable >> $L/build-test.log 2>&1
export PYTHONPATH=/tmp/g6-fable/site:/tmp/g6-fable
# 1. the audit's own tests
$V/bin/pytest -q tests/test_audit*.py -p no:cacheprovider > $L/audit-tests.log 2>&1
# 2. the packet's three wrong kernels, the baseline being my build
sed 's|PYTHONPATH=\$PWD$|PYTHONPATH=/tmp/g6-fable/site:$PWD|' kernel/reviews/G6-evidence/mutants/run.sh > $L/run-theirs.sh
( unset PYTHONPATH; sh $L/run-theirs.sh $L/three ) > $L/three.out 2>&1; echo "exit $?" >> $L/three.out
# 3. the session's own path: a wrong engine and a wrong checker together
rm -rf /tmp/g6-wrong && mkdir -p /tmp/g6-wrong && tar -cf - --exclude target kernel | tar -xf - -C /tmp/g6-wrong
$V/bin/python - <<'PY'
p = "/tmp/g6-wrong/kernel/crates/aida-proofstate/src/state.rs"
s = open(p).read()
old = "                Some(p) if p == g.prop => closed(leaf(g.side, *x)),\n                Some(_) => Err(Error::NotTrivial.into()),"
assert s.count(old) == 1
open(p, "w").write(s.replace(old, "                Some(_) => closed(leaf(g.side, *x)),"))
p = "/tmp/g6-wrong/kernel/crates/aida-kernel/src/check.rs"
s = open(p).read()
old = "Some(p) if p == a => Ok(()),\n            Some(_) => self.fail(Error::NotTrivial),"
assert s.count(old) == 1
open(p, "w").write(s.replace(old, "Some(_) => Ok(()),"))
PY
build /tmp/g6-wrong/kernel /tmp/g6-wrong > $L/wrong-build.log 2>&1
env PYTHONPATH=/tmp/g6-wrong/site:/tmp/g6-fable ACDC_AUDIT_DIR=$L/audit-wrong $V/bin/python $L/audit_path.py wrong > $L/path-wrong.log 2>&1
env PATH=$HOME/.cargo/bin:/usr/bin:/bin ACDC_AUDIT_DIR=$L/audit-right $V/bin/python $L/audit_path.py right > $L/path-right.log 2>&1
# 4. the whole suite, both backends compared
env ACDC_BACKEND=shadow ACDC_SHADOW_LOG=$L/mismatch-shadow.jsonl ACDC_SHADOW_STATS=$L/stats-shadow.jsonl \
  $V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/suite-shadow.log 2>&1
grep -E "^FAILED" $L/suite-shadow.log | sed "s/ - .*//" | sort > $L/failed-shadow.txt
date > $L/done
