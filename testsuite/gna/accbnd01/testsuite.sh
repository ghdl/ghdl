#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze accbnd01.vhdl
elab_simulate accbnd01
if "$GHDL" --version | grep -q "JIT code generator"; then
  elab_simulate --interp accbnd01
fi

clean

echo "Test successful"
