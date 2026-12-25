#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze choice.vhdl
elab_simulate choice

clean

echo "Test successful"
