#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

synth_only assertclk
rm -f syn_assertclk.vhdl

synth_failure edgedata.vhdl -e

clean

echo "Test successful"
