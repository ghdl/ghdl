#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
synth_only tester
clean

synth -gdata_bits=8 tester.vhdl -e tester > syn_tester8.vhdl

rm -f syn_tester8.vhdl
clean

echo "Test successful"
