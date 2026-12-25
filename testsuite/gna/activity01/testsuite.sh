#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze activity01.vhdl
elab_simulate activity01

clean

echo "Test successful"
