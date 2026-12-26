#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

for keep in yes no; do
  GHDL_SYNTH_FLAGS=--keep-hierarchy=$keep
  synth_tb flatinout01
done

synth_failure --std=08 --keep-hierarchy=no err1.vhdl -e

echo "Test successful"
