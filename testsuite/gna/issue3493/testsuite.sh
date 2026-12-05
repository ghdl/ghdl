#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze arctan_bench.vhdl
elab_simulate arctan_bench

analyze repro.vhdl
elab_simulate repro

clean

echo "Test successful"
