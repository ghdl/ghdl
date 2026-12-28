#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

for t in setbit setrange setvar; do
  synth_tb $t
  synth $t.vhdl -e > syn_$t.vhdl
  grep -q "process (" syn_$t.vhdl
  rm -f syn_$t.vhdl
done

synth_failure setclr.vhdl -e

clean

echo "Test successful"
