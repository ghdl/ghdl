#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

analyze conststatic01.vhdl
elab_simulate conststatic01

clean

echo "Test successful"
