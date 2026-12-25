#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze sigparam01.vhdl
elab_simulate sigparam01
if "$GHDL" --version | grep -q "JIT code generator"; then
  elab_simulate --interp sigparam01
fi

clean

echo "Test successful"
