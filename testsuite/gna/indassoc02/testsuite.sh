#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze indassoc02.vhdl
elab_simulate indassoc02

clean

echo "Test successful"
