#! /bin/sh

. ../../testenv.sh

#  A constant of an unconstrained subtype is locally static only since vhdl-08.
export GHDL_STD_FLAGS=--std=93
for f in mre.vhdl min_repro.vhdl constbit.vhdl; do
  analyze_failure $f
done
clean

export GHDL_STD_FLAGS=--std=08
analyze mre.vhdl
analyze min_repro.vhdl
analyze constbit.vhdl
elab_simulate constbit
analyze const08.vhdl
elab_simulate const08
clean

echo "Test successful"
