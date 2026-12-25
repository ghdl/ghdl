#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze bytereg.vhdl
elab_simulate bytereg

clean

echo "Test successful"
