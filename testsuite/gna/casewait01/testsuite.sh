#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze casewait01.vhdl
elab_simulate casewait01
if "$GHDL" --version | grep -q "JIT code generator"; then
  "$GHDL" --elab-run $GHDL_STD_FLAGS --interp casewait01
fi

clean

echo "Test successful"
