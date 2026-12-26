#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze pathname01.vhdl
elab_simulate pathname01

clean

echo "Test successful"
