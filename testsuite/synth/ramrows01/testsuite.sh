#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS="--std=08 -frelaxed"
synth_tb ramrows01

echo "Test successful"
