#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze alias1.vhdl
elab_simulate alias1

# Different entities.
analyze_failure alias2.vhdl

clean

echo "Test successful"
