#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze delayed04.vhdl
elab_simulate delayed04

clean

echo "Test successful"
