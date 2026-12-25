#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
synth_tb inout02

GHDL_SYNTH_FLAGS=--keep-hierarchy=no
synth_tb inout02

echo "Test successful"
