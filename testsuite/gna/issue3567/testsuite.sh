#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze asserts.vhdl
elab_simulate asserts_tb > asserts_tb.out 2>&1
cat asserts_tb.out
grep -q "assertion in an instance" asserts_tb.out

rm -f asserts_tb.out
clean

echo "Test successful"
