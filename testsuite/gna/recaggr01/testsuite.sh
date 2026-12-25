#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

analyze recaggr01.vhdl
elab_simulate recaggr01

clean

echo "Test successful"
