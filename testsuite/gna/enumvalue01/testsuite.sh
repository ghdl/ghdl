#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze enumvalue01.vhdl
elab_simulate enumvalue01

clean

echo "Test successful"
