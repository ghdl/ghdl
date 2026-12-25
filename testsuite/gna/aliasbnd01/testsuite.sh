#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze aliasbnd01.vhdl
elab_simulate aliasbnd01
if "$GHDL" --version | grep -q "JIT code generator"; then
  elab_simulate --interp aliasbnd01
fi

clean

echo "Test successful"
