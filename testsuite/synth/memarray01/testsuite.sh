#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
synth_tb banks
synth_tb rows

#  One RAM per element of the array.
synth banks.vhdl -e banks > syn_banks.vhdl 2> ram.log
test $(grep -c 'found RAM' ram.log) -eq 4
rm -f ram.log
clean

echo "Test successful"
