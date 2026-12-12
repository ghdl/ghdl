#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze count_repetition.vhdl

clean

echo "Test successful"
