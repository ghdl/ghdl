#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

# Interface types and subprograms through components.
# Direct simulation of generic types needs static elaboration.
if ghdl_is_preelaboration; then
  analyze subs.vhdl syn.vhdl tb_syn.vhdl
  elab_simulate tb_syn --assert-level=error
  clean
fi

synth subs.vhdl syn.vhdl -e syn > syn_syn.vhdl
analyze syn_syn.vhdl
analyze tb_syn.vhdl
elab_simulate tb_syn --assert-level=error
clean

echo "Test successful"
