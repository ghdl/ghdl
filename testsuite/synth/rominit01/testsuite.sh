#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
for t in rom04; do
    synth_tb $t
done

echo "Test successful"
