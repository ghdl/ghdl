#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze interpempty01.vhdl
elab_simulate interpempty01
if "$GHDL" --version | grep -q "JIT code generator"; then
  "$GHDL" --elab-run $GHDL_STD_FLAGS --interp interpempty01
fi

clean

echo "Test successful"
