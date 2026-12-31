#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze edge.vhdl
elab_simulate edge
analyze nest.vhdl
elab_simulate nest

clean

echo "Test successful"
