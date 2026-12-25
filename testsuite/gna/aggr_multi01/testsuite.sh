#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze sens.vhdl
elab_simulate sens

analyze_failure bound.vhdl

clean

echo "Test successful"
