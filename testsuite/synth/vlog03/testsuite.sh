#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

#  Signed mod and rem, translated to verilog and back to vhdl.
synth_tb vlog03
synth --out=verilog vlog03.vhdl -e vlog03 > syn_vlog03.v
synth syn_vlog03.v -e vlog03 > syn_vlog03_2.vhdl
analyze syn_vlog03_2.vhdl tb_vlog03.vhdl
elab_simulate tb_vlog03 --ieee-asserts=disable-at-0 --assert-level=error
clean

#  No vhdl in the verilog output.
synth --out=verilog psl01.vhdl -e psl01 > syn_psl01.v
if grep "severity" syn_psl01.v; then
  echo "vhdl assertion in verilog output"
  exit 1
fi
grep -F '$warning' syn_psl01.v
grep -F '$info' syn_psl01.v

echo "Test successful"
