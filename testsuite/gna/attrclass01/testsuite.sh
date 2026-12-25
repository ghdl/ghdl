#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS="--std=08 -frelaxed"
analyze attrclass01.vhdl
elab_simulate attrclass01 --stop-time=1ns

clean

echo "Test successful"
