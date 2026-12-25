#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

synth_vlg2vhd vlog04
analyze syn_vlog04.vhdl tb_vlog04.vhdl
elab_simulate tb_vlog04 --ieee-asserts=disable-at-0 --assert-level=error
clean

echo "Test successful"
