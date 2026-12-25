#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze convbnd01.vhdl
elab_simulate convbnd01
if "$GHDL" --version | grep -q "JIT code generator"; then
  elab_simulate --interp convbnd01
fi

clean

echo "Test successful"
