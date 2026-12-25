#! /bin/sh

. ../../testenv.sh

synth_tb logicidx01

GHDL_STD_FLAGS=--std=08
synth_tb logicidx01

echo "Test successful"
