#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

analyze tb.vhdl
elab_simulate tb > tb.out 2>&1
grep "part 1 ok" tb.out
grep "part 2 ok" tb.out

analyze dir.vhdl
elab_simulate_failure dir

rm -f tb.out
clean

echo "Test successful"
