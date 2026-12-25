#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze rejact01.vhdl
elab_simulate rejact01

clean

echo "Test successful"
