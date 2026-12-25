#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze port_open01.vhdl
elab_simulate port_open01
if "$GHDL" --version | grep -q "JIT code generator"; then
  elab_simulate --interp port_open01
fi

clean

echo "Test successful"
