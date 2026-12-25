#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
for t in shift02; do
    synth_tb $t
    GHDL_SYNTH_FLAGS=--out=vhdl-ieee synth_tb $t
done


echo "Test successful"
