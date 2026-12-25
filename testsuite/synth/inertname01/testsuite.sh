#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
synth_tb inertname01

analyze_failure err01.vhdl
analyze_failure --std=93 inertname01.vhdl

clean

echo "Test successful"
