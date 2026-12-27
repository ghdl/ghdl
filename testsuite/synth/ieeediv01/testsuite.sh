#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

# The dividers of the netlist may see a zero divisor during a delta cycle.
analyze sdiv.vhdl tb_sdiv.vhdl
elab_simulate tb_sdiv --ieee-asserts=disable
clean

synth sdiv.vhdl -e sdiv > syn_sdiv.vhdl
analyze syn_sdiv.vhdl tb_sdiv.vhdl
elab_simulate tb_sdiv --ieee-asserts=disable
clean

rm -f syn_sdiv.vhdl

echo "Test successful"
