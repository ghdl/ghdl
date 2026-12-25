#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze resolv04.vhdl
elab_simulate resolv04

clean

echo "Test successful"
