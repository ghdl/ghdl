#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze targ.vhdl
elab_simulate targ

clean

echo "Test successful"
