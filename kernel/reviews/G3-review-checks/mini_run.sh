#!/bin/zsh
# G3 review reruns on the Mac Mini, in /tmp/g3-fable (git archive of cc6f0cf).
export PATH=$HOME/.cargo/bin:$PATH
cd /tmp/g3-fable
PY=$HOME/Work/Uni/fellowship-mod-kernel/.venv/bin/python
L=/tmp/g3-fable/logs; mkdir -p $L
( cd kernel && cargo build --release -q 2>&1 | tail -5; cargo test -q 2>&1 | grep -E "^test result|FAILED|panicked" ) > $L/build-test.log 2>&1
shasum -a 256 kernel/target/release/aida-kernel wrap/fellowship/fsp >> $L/build-test.log
echo step1 > $L/progress
( cd kernel && /tmp/aida-kernel-m3.loVQjtfo/tools/bin/cargo-mutants mutants -p aida-kernel -j 4 --timeout 60 -o /tmp/g3-fable/mutants-out 2>&1 | tail -15 ) > $L/mutants.log 2>&1
echo step2 >> $L/progress
$PY kernel/tools/check_text_growth.py kernel/target/release/aida-kernel > $L/growth-text.log 2>&1
echo step3 >> $L/progress
$PY kernel/tools/gen_fuzz.py kernel/target/release/aida-kernel --count 20000 --start 1000000 --jobs 9 --failures /tmp/g3-fable/fail-gen > $L/generator-unseen.log 2>&1
echo step4 >> $L/progress
$PY kernel/tools/check_corpus.py kernel/target/release/aida-kernel $HOME/Work/Uni/fellowship-mod-kernel/kernel/corpus-full --log $L/check-full.log > $L/check-full.out 2>&1
echo step5 >> $L/progress
$PY /tmp/g3-fable/hand_mutants.py > $L/hand_mutants.log 2>&1
echo done >> $L/progress
