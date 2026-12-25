#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze univ_div01.vhdl
elab_simulate univ_div01
if "$GHDL" --version | grep -q "JIT code generator"; then
  elab_simulate --interp univ_div01
fi

clean

echo "Test successful"
