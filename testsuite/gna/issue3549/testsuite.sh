#!/bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

analyze paren_boolean.vhdl
analyze_failure braced_sequence.vhdl 2> braced_sequence.out
grep -F "'[->' not allowed on a SERE" braced_sequence.out
grep -F "'[=' not allowed on a SERE" braced_sequence.out

clean
rm -f braced_sequence.out

echo "Test successful"
