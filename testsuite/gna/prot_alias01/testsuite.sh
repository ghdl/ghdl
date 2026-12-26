#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze prot_alias01.vhdl
elab_simulate prot_alias01
if "$GHDL" --version | grep -q "JIT code generator"; then
  elab_simulate --interp prot_alias01
fi

clean

echo "Test successful"
