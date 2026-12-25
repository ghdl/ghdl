#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

synth_tb conv_arr01 pkg.vhdl

if "$GHDL" --version | grep -q "JIT code generator"; then
  analyze pkg.vhdl conv_arr01.vhdl tb_conv_arr01.vhdl
  elab_simulate --interp tb_conv_arr01
  clean
fi

echo "Test successful"
