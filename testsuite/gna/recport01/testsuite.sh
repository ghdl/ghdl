#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze recport01.vhdl
elab_simulate recport01

clean

echo "Test successful"
