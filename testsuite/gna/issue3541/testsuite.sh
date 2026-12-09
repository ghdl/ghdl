#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze repro_pkg.vhdl
analyze repro_tb.vhdl
elab_simulate repro_tb

analyze repro_pkg1.vhdl
analyze repro_tb1.vhdl
elab_simulate repro_tb1

analyze repro_pkg2.vhdl
analyze repro_tb2.vhdl
elab_simulate repro_tb2

clean

echo "Test successful"
