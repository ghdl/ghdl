#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze subpkginst01.vhdl
elab_simulate subpkginst01

clean

echo "Test successful"
