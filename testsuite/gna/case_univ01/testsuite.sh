#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze case_univ.vhdl
elab_simulate case_univ

clean

echo "Test successful"
