#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze recordport01.vhdl
elab_simulate recordport01

clean

echo "Test successful"
