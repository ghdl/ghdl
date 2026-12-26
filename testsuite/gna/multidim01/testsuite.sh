#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze multidim01.vhdl
elab_simulate multidim01

clean

echo "Test successful"
