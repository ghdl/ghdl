#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze restrict.vhdl
elab_simulate restrict01

if ghdl_has_feature restrict01 jit; then
  simulate restrict01 --interp
fi

clean

echo "Test successful"
