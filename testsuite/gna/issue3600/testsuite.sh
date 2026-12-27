#! /bin/sh

. ../../testenv.sh

for std in 93 08; do
  export GHDL_STD_FLAGS=--std=$std
  analyze repro.vhdl
  elab_simulate repro

  # Not a slice.
  analyze_failure err_call.vhdl
  analyze_failure err_overload.vhdl

  clean
done

echo "Test successful"
