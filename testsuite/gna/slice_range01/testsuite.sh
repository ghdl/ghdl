#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze slice_range01.vhdl
elab_simulate slice_range01
if "$GHDL" --version | grep -q "JIT code generator"; then
  elab_simulate --interp slice_range01
fi

analyze slice_range02.vhdl
elab_simulate slice_range02

clean

echo "Test successful"
