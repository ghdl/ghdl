#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze psl_defclk01.vhdl
elab_simulate psl_defclk01
elab_simulate_failure psl_defclk01 -ggood=false

clean

echo "Test successful"
