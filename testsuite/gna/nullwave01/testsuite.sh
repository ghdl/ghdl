#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze nullwave01.vhdl
elab_simulate nullwave01

clean

echo "Test successful"
