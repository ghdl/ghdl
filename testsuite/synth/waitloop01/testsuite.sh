#! /bin/sh

. ../../testenv.sh

synth_failure waitloop01.vhdl -e
synth_failure waitloop02.vhdl -e

echo "Test successful"
