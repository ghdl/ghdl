#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze collapse01.vhdl
elab_simulate collapse01

clean

echo "Test successful"
