#! /bin/sh

. ../../testenv.sh

synth --std=08 --latches latchoff01.vhdl -e > syn_latchoff01.vhdl

echo "Test successful"
