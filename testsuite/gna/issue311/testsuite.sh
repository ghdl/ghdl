#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze def1.vhdl
elab_simulate def1

# Associated with open.
analyze def3.vhdl
elab_simulate def3

# No conforming subprogram.
analyze_failure def2.vhdl

clean

echo "Test successful"
