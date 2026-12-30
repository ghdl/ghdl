#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze repro.vhdl
elab_simulate repro

analyze bad.vhdl
for t in 1 2 3; do
    elab_simulate_failure bad -gt=$t
done

clean

echo "Test successful"
