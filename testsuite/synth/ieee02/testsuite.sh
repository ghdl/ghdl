#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
synth_tb neg01
synth_tb cmp01

GHDL_STD_FLAGS="--std=08 -fsynopsys"
synth_tb conf01

echo "Test successful"
