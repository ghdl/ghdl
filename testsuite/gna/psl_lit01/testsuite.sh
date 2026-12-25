#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze psl_lit01.vhdl
elab_simulate psl_lit01 --assert-level=error

clean

echo "Test successful"
