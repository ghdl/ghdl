#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze pslclk01.vhdl tb_pslclk01.vhdl
elab_simulate tb_pslclk01 --assert-level=error
clean

synth_only pslclk01

#  Not an edge.
synth_failure err01.vhdl -e

echo "Test successful"
