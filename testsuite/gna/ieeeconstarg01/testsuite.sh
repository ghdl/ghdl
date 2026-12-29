#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze ieeeconstarg01.vhdl
elab_simulate ieeeconstarg01

clean

echo "Test successful"
