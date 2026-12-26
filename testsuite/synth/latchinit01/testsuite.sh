#! /bin/sh

. ../../testenv.sh

GHDL_SYNTH_FLAGS=--latches

synth_tb latchinit01

echo "Test successful"
