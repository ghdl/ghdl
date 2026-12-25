#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze aggrtarg01.vhdl
elab_simulate aggrtarg01

analyze aggrtarg02.vhdl
elab aggrtarg02
simulate aggrtarg02
simulate aggrtarg02 -gtest=5
for t in 1 2 3 4 6 7; do
  simulate_failure aggrtarg02 -gtest=$t
done

clean

echo "Test successful"
