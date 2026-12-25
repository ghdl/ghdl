#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze aggrvec01.vhdl
elab_simulate aggrvec01

analyze aggrvec02.vhdl
elab aggrvec02
simulate aggrvec02 -gk=0
for k in 1 2 3 4 5 6 7 8 9; do
  simulate_failure aggrvec02 -gk=$k
done

clean

echo "Test successful"
