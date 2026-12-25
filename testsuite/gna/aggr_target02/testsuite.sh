#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze aggr.vhdl
elab_simulate aggr

clean

echo "Test successful"
