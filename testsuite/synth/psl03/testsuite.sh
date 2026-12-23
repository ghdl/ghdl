#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

synth empty1.vhdl -e empty1 > syn_empty1.vhdl
analyze syn_empty1.vhdl
clean

#  Must be a proper error, not a crash.
synth_failure err_next_event1.vhdl -e err_next_event1 2> err.log
grep -q "err_next_event1.vhdl:12:.*:error:" err.log
rm -f err.log syn_empty1.vhdl

clean

echo "Test successful"
