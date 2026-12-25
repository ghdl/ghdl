#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze aggrtarg04.vhdl
elab_simulate aggrtarg04

analyze aggrtarg05.vhdl
for i in 0 1 2 3 4 5 6 7; do
  elab_simulate_failure aggrtarg05 -gn=$i > /dev/null
done

clean

echo "Test successful"
