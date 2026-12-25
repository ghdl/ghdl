#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze outread01.vhdl
elab_simulate outread01

clean

echo "Test successful"
