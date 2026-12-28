#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze extuse.vhdl tb_extuse.vhdl
elab_simulate tb_extuse
if "$GHDL" --version | grep -q "JIT code generator"; then
  "$GHDL" --elab-run $GHDL_STD_FLAGS --interp tb_extuse
fi
clean

echo "Test successful"
