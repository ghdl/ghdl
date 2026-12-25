#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze indassoc03.vhdl
elab_simulate indassoc03

clean

echo "Test successful"
