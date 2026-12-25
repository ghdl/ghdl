#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

synth bb1.vhdl -e bb1 > syn_bb1.vhdl
analyze bb1_box.vhdl bb1.vhdl syn_bb1.vhdl tb_bb1.vhdl
elab_simulate tb_bb1

clean

echo "Test successful"
