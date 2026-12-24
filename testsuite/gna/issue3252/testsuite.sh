#! /bin/sh

. ../../testenv.sh

for std in 93 08; do
  export GHDL_STD_FLAGS=--std=$std
  analyze mre.vhdl
  analyze min_repro.vhdl
  clean
done

export GHDL_STD_FLAGS=--std=93
analyze const93.vhdl
elab_simulate const93
clean

export GHDL_STD_FLAGS=--std=08
analyze const08.vhdl
elab_simulate const08
clean

echo "Test successful"
