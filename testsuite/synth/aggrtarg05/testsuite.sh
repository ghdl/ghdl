#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

synth_tb aggrtarg05

if "$GHDL" --version | grep -q "JIT code generator"; then
  analyze aggrtarg05.vhdl tb_aggrtarg05.vhdl
  "$GHDL" --elab-run $GHDL_STD_FLAGS --interp tb_aggrtarg05
  clean
fi

echo "Test successful"
