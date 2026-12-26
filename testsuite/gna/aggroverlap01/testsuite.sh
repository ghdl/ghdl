#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze aggroverlap01.vhdl
elab_simulate aggroverlap01
if "$GHDL" --version | grep -q "JIT code generator"; then
  "$GHDL" --elab-run $GHDL_STD_FLAGS --interp aggroverlap01
fi

clean

echo "Test successful"
