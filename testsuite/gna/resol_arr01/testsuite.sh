#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze resol_arr01.vhdl
elab_simulate resol_arr01
if "$GHDL" --version | grep -q "JIT code generator"; then
  elab_simulate --interp resol_arr01
fi

clean

echo "Test successful"
