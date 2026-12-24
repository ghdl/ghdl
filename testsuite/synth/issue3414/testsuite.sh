#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
synth ent.vhdl -e tb > syn_tb.vhdl
analyze syn_tb.vhdl

rm -f syn_tb.vhdl
clean

echo "Test successful"
