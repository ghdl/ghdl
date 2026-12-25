#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
synth_tb conv03 pkg_conv03.vhdl
synth_tb conv04 pkg_conv03.vhdl

echo "Test successful"
