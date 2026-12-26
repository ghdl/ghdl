#! /bin/sh

. ../../testenv.sh


synth_tb latchcst01

synth_failure latchcst02.vhdl -e latchcst02

clean

echo "Test successful"
