#!/bin/zsh
# Gate G7 packet: the wrong engine of G5 and the three wrong kernels of G6 once more, on a fresh
# archive of the final commit (src/, from the MacBook), the Mini's pinned fsp copied in.
# Nothing is installed: each module is built with maturin into a folder of its own.
R=$HOME/Work/Uni/fellowship-mod-kernel
S=$R/bench-out/m9/controls
L=$S/logs
V=$R/.venv
export PATH=$HOME/.cargo/bin:/opt/homebrew/bin:$PATH
mkdir -p $L
cd $S/src
cp $R/wrap/fellowship/fsp wrap/fellowship/fsp
ln -sfn $V .venv
export ACDC_FSP=$S/src/wrap/fellowship/fsp
build() {  # $1: the kernel folder, $2: where the module goes
  ( cd $1/crates/aida-kernel-py && PYO3_PYTHON=$V/bin/python $V/bin/maturin build --release --offline -q -o $2/wheel 2>&1 | tail -1 )
  mkdir -p $2/site && ( cd $2/site && unzip -q -o ../wheel/*.whl )
}
( $V/bin/python kernel/tools/reference.py 2>&1 | tail -2
  cd kernel && cargo build --release --offline -q 2>&1 | tail -2; cargo test -q --offline --workspace 2>&1 | grep -E "test result|FAILED|panicked" | sort | uniq -c ) > $L/build-test.log 2>&1
build $S/src/kernel $S/base >> $L/build-test.log 2>&1
# 0. the baseline: the audit's tests, the adversarial certificates, the shadow suite
env PYTHONPATH=$S/base/site:$S/src $V/bin/pytest -q tests/test_audit*.py -p no:cacheprovider > $L/audit-tests.log 2>&1
kernel/target/release/aida-kernel check kernel/tests/adversarial/terms/*.cert > $L/adversarial.log 2>&1; echo "exit $?" >> $L/adversarial.log
# 1. G5: an engine whose `axiom x` closes a goal whatever x proves
rm -rf $S/g5 && mkdir -p $S/g5 && tar -cf - --exclude target kernel | tar -xf - -C $S/g5
$V/bin/python - "$S/g5" <<'PY'
import sys
p = sys.argv[1] + "/kernel/crates/aida-proofstate/src/state.rs"
s = open(p).read()
old = """                Some(p) if p == g.prop => closed(leaf(g.side, *x)),
                Some(_) => Err(Error::NotTrivial.into()),
            }
        }
        _ => Err(StepError::NeedArgs("at most one identifier")),"""
new = """                Some(_) => closed(leaf(g.side, *x)),
            }
        }
        _ => Err(StepError::NeedArgs("at most one identifier")),"""
assert s.count(old) == 1
s = s.replace(old, new)
old2 = """            Some(p) if p == g.prop => closed(leaf(Side::Left, x)),
            Some(_) => Err(Error::NotTrivial.into()),"""
assert s.count(old2) == 1
open(p, "w").write(s.replace(old2, "            Some(_) => closed(leaf(Side::Left, x)),"))
PY
build $S/g5/kernel $S/g5 > $L/g5-build.log 2>&1
env PYTHONPATH=$S/g5/site:$S/src $V/bin/python kernel/reviews/G5-review-checks/wrong_step.py > $L/g5-wrong-step.log 2>&1
env PYTHONPATH=$S/base/site:$S/src $V/bin/python kernel/reviews/G5-review-checks/wrong_step.py > $L/g5-right-step.log 2>&1
env PYTHONPATH=$S/g5/site:$S/src ACDC_BACKEND=shadow ACDC_SHADOW_LOG=$L/g5-mismatch-wrong.jsonl \
  $V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/g5-suite-wrong-shadow.log 2>&1
# 2. G6: the three wrong kernels (fresh-variable check removed, Delta-down not applied, == always equal)
sed 's|PYTHONPATH=\$PWD$|PYTHONPATH='$S'/base/site:$PWD|' kernel/reviews/G6-evidence/mutants/run.sh > $L/g6-run.sh
( unset PYTHONPATH; sh $L/g6-run.sh $L/g6-three ) > $L/g6-three.out 2>&1; echo "exit $?" >> $L/g6-three.out
# 3. G6: a session on the kernel backend with a wrong engine and a wrong checker together
rm -rf $S/g6w && mkdir -p $S/g6w && tar -cf - --exclude target kernel | tar -xf - -C $S/g6w
$V/bin/python - "$S/g6w" <<'PY'
import sys
p = sys.argv[1] + "/kernel/crates/aida-proofstate/src/state.rs"
s = open(p).read()
old = "                Some(p) if p == g.prop => closed(leaf(g.side, *x)),\n                Some(_) => Err(Error::NotTrivial.into()),"
assert s.count(old) == 1
open(p, "w").write(s.replace(old, "                Some(_) => closed(leaf(g.side, *x)),"))
p = sys.argv[1] + "/kernel/crates/aida-kernel/src/check.rs"
s = open(p).read()
old = "Some(p) if p == a => Ok(()),\n            Some(_) => self.fail(Error::NotTrivial),"
assert s.count(old) == 1
open(p, "w").write(s.replace(old, "Some(_) => Ok(()),"))
PY
build $S/g6w/kernel $S/g6w > $L/g6w-build.log 2>&1
env PYTHONPATH=$S/g6w/site:$S/src ACDC_AUDIT_DIR=$L/audit-wrong $V/bin/python kernel/reviews/G6-review-checks/audit_path.py wrong > $L/g6-path-wrong.log 2>&1
env PATH=$HOME/.cargo/bin:/usr/bin:/bin PYTHONPATH=$S/base/site:$S/src ACDC_AUDIT_DIR=$L/audit-right $V/bin/python kernel/reviews/G6-review-checks/audit_path.py right > $L/g6-path-right.log 2>&1
# 4. the baseline shadow suite
env PYTHONPATH=$S/base/site:$S/src ACDC_BACKEND=shadow ACDC_SHADOW_LOG=$L/base-mismatch-shadow.jsonl \
  $V/bin/pytest -q -n auto -m "slow or not slow" tests -p no:cacheprovider > $L/base-suite-shadow.log 2>&1
date > $L/done
