#! /bin/sh

. ../../testenv.sh

#  The direction of the slice is not the one of the prefix: this is an error,
#  even for a null slice.
export GHDL_STD_FLAGS=--std=08
analyze slicedir01.vhdl
elab_simulate_failure slicedir01

clean

echo "Test successful"
