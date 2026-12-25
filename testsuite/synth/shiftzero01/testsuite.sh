#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS="--std=08 -fsynopsys"
for t in shift01; do
    synth_tb $t
done

echo "Test successful"
