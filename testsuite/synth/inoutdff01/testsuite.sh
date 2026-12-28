#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

#  A register on an inout port.
synth_tb inoutreg
synth inoutreg.vhdl -e > syn_inoutreg.vhdl
grep -q "process (" syn_inoutreg.vhdl
rm -f syn_inoutreg.vhdl

#  An incompletely assigned inout port is a latch.
synth_failure inoutlatch.vhdl -e

clean

echo "Test successful"
