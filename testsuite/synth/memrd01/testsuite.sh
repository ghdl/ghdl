#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
for t in mem01 mem02 mem03; do
    synth_tb $t
done

#  Still a RAM.
synth mem01.vhdl -e mem01 2>&1 | grep "found RAM"

echo "Test successful"
