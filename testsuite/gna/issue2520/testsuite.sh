#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze conv.vhdl
elab_simulate conv

analyze conv_err.vhdl
elab_simulate_failure conv_err

clean

echo "Test successful"
