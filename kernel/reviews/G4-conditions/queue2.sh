#!/bin/zsh -l
# After the G4 conditions' runs: (R) what the stale aida-kernel had touched, rerun with a clean
# build of the same sources; (B-E) the kernel with plan item 32 a and c; (F) the shadow run with
# route_mutants under the new kernel; (R2) the triple check with the clean pre-change build.
cd ~/Work/Uni/fellowship-mod-kernel
export ACDC_FSP=$PWD/wrap/fellowship/fsp PATH=$HOME/.cargo/bin:/opt/homebrew/bin:$PATH
O=bench-out/g4c2
log() { echo "$1 $(date)" >> $O/queue.log; }
OLD=$O/aida-kernel-clean-pre32
cp kernel/target/release/aida-kernel $OLD
shasum -a 256 $OLD > $O/hashes.txt
log R1-corpus-full
.venv/bin/python kernel/tools/check_corpus.py $OLD kernel/corpus-full --log $O/R1-corpus-full.log > $O/R1-corpus-full.out 2>&1
log R4-adversarial
.venv/bin/python $O/adversarial_table.py $OLD $O/R4-adversarial-terms.md kernel/reviews/G4-evidence/adversarial-terms.md > $O/R4-adversarial.out 2>&1
log R6-timing
gzip -dc bench/kernel-2026-12/doubled-chain-k9.cert.gz > $O/k9.cert
for i in 1 2 3 4 5; do $OLD check --recorded --timing 1 $O/k9.cert; done > $O/R6-timing.log 2>&1
log S-sweep
.venv/bin/python kernel/tools/typecheck_sweep.py $O/typecheck-sweep.jsonl --jobs 8 > $O/S-typecheck-sweep.log 2>&1
log B-regenerate
.venv/bin/python kernel/tools/trace_to_cert.py kernel/corpus-full > $O/B-trace_to_cert.log 2>&1
.venv/bin/python kernel/tools/curate_corpus.py kernel/corpus-full kernel/corpus > $O/B-curate.log 2>&1
log B-build
make kernel > $O/B-make-kernel.log 2>&1
make -o install kernel-check > $O/B-kernel-check.log 2>&1
echo "kernel-check exit $?" >> $O/B-kernel-check.log
NEW=kernel/target/release/aida-kernel
shasum -a 256 $NEW >> $O/hashes.txt
.venv/bin/python kernel/tools/check_corpus.py $NEW kernel/corpus-full --log $O/B-corpus-full.log > $O/B-corpus-full.out 2>&1
.venv/bin/python bench-out/g4c/verdict_diff.py $OLD $NEW kernel/corpus-full/certs $O/B-changed-full.jsonl > $O/B-changed-full.log 2>&1
.venv/bin/python bench-out/g4c/verdict_diff.py $OLD $NEW kernel/corpus/certs $O/B-changed-committed.jsonl > $O/B-changed-committed.log 2>&1
log C-mutants
rm -rf $O/mut-src $O/mutants && mkdir -p $O/mut-src
tar -cf - --exclude "kernel/target" --exclude "kernel/target-*" kernel/Cargo.toml kernel/Cargo.lock kernel/crates kernel/.cargo kernel/rustfmt.toml kernel/corpus kernel/tests 2>/dev/null | tar -C $O/mut-src -xf -
(cd $O/mut-src/kernel && cargo mutants -p aida-kernel -j 4 --timeout 60 --output ../mutants) > $O/C-mutants.log 2>&1
log D-generator
.venv/bin/python kernel/tools/gen_fuzz.py $NEW --start 600000 --count 3000 --jobs 8 --failures $O/gen-fail > $O/D-generator.log 2>&1
log E-binding
.venv/bin/pytest -q -p no:cacheprovider -n 8 tests/test_kernel_binding.py > $O/E-binding.log 2>&1
.venv/bin/python $O/adversarial_table.py $NEW $O/E-adversarial-terms.md > $O/E-adversarial.out 2>&1
log F-route_mutants
.venv/bin/python kernel/tools/route_mutants.py $O/rm-all.jsonl --jobs 8 --lk-in-lj > $O/F-rm-all.log 2>&1
log F-shadow
rm -f $O/shadow-mismatches.jsonl $O/shadow-stats.jsonl
ACDC_PARSER=shadow ACDC_TYPECHECK_ROUTE=shadow ACDC_SHADOW_LOG=$O/shadow-mismatches.jsonl ACDC_SHADOW_STATS=$O/shadow-stats.jsonl .venv/bin/pytest -q -n auto -p no:cacheprovider -m "slow or not slow" tests > $O/F-shadow-suite.log 2>&1
if [ -e $O/shadow-mismatches.jsonl ]; then echo "mismatch log EXISTS: $(wc -l < $O/shadow-mismatches.jsonl) line(s)" >> $O/queue.log; else echo "no mismatch log" >> $O/queue.log; fi
log R2-triple
.venv/bin/python kernel/tools/triple_check.py $OLD kernel/corpus-full $O/triple --jobs 8 > $O/R2-triple.log 2>&1
log done
