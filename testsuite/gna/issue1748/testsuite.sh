#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

analyze -g null_acc.vhdl
elab_simulate_failure -g null_acc > null_acc.out 2>&1
grep "NULL access dereferenced" null_acc.out
# The process is displayed.
grep "instance: .*null_acc" null_acc.out
if [ "$("$GHDL" version backend)" = "mcode" ]; then
    grep "null_acc.vhdl:11" null_acc.out
fi

rm -f null_acc.out
clean

echo "Test successful"
