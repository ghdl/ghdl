#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze parse01.vhdl
analyze_failure parse02.vhdl

clean

echo "Test successful"
