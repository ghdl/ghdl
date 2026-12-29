#! /bin/sh

. ../../testenv.sh

# A formal generic package (local_pkg) with an explicit (non "<>") generic
# map aspect, associated with an actual package instantiation.  See
# issue3315.
export GHDL_STD_FLAGS="--std=08"

analyze ram.vhdl test_ram.vhdl

# The testbench ends with a report of severity failure.
elab_simulate_failure testbench > sim.out 2>&1
cat sim.out
grep -q "TESTS FINISHED" sim.out
rm -f sim.out

clean

echo "Test successful"
