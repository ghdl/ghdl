#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=-fsynopsys
synth_tb negint01

#  The original cannot be simulated, as the libraries use 32 bit integers.
GHDL_STD_FLAGS=--std=08
synth --finteger64 large.vhdl -e large > syn_large.vhdl
analyze syn_large.vhdl tb_large.vhdl
elab_simulate tb_large --ieee-asserts=disable-at-0
clean

echo "Test successful"
