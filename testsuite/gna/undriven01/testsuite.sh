#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze undriven01.vhdl
elab_simulate undriven01

clean

echo "Test successful"
