#! /bin/sh

. ../../testenv.sh

if ghdl_is_preelaboration; then
  export GHDL_STD_FLAGS=--std=08

  analyze tb.vhdl
  analyze tb2.vhdl

  clean
fi

echo "Test successful"
