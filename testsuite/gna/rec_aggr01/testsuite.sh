#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze rec_aggr01.vhdl
elab_simulate rec_aggr01
if "$GHDL" --version | grep -q "JIT code generator"; then
  elab_simulate --interp rec_aggr01
fi

clean

echo "Test successful"
