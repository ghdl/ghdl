#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS="--std=08 -fsynopsys"
synth_tb arithmul01

echo "Test successful"
