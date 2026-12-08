#!/bin/zsh
# The reviewer's wrong engine (kernel/reviews/G5-review-checks/g5.sh): axiom x and moxia x close a
# goal whatever x states.  Built into its own folder; the project's module is not touched.
set -e
cd ~/Work/Uni/fellowship-mod-kernel
export PATH=$HOME/.cargo/bin:$PATH
V=$PWD/.venv
W=$PWD/bench-out/m7/wrong
rm -rf $W && mkdir -p $W
tar -cf - --exclude target kernel/crates kernel/Cargo.toml kernel/Cargo.lock | tar -xf - -C $W
$V/bin/python - <<'PY'
p = "bench-out/m7/wrong/kernel/crates/aida-proofstate/src/state.rs"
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
s = s.replace(old2, "            Some(_) => closed(leaf(Side::Left, x)),")
open(p, "w").write(s)
print("patched")
PY
( cd $W/kernel/crates/aida-kernel-py && PYO3_PYTHON=$V/bin/python CARGO_TARGET_DIR=$W/target $V/bin/maturin build --release -q -o $W/wheel 2>&1 | tail -1 )
mkdir -p $W/site && ( cd $W/site && unzip -q -o ../wheel/*.whl )
PYTHONPATH=$W/site ACDC_FSP=$PWD/wrap/fellowship/fsp $V/bin/python -c "import aida_kernel, sys; print(aida_kernel.__file__)"
PYTHONPATH=$W/site ACDC_FSP=$PWD/wrap/fellowship/fsp $V/bin/python kernel/tools/random_steps.py --seeds 9000:9300 --show 2 --out $W/random-wrong.jsonl > $W/random-wrong.log 2>&1 || true
tail -1 $W/random-wrong.log
