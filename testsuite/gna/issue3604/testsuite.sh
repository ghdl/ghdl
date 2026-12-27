#! /bin/sh

. ../../testenv.sh

for std in 93 08; do
  export GHDL_STD_FLAGS=--std=$std
  analyze repro.vhdl
  elab_simulate repro

  #  A range is not an expression.
  for f in err_*.vhdl; do
    analyze_failure $f
  done

  clean
done

echo "Test successful"
