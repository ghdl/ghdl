#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
#  The severity of the second assertion is not known, so it is an error.
if synth report01.vhdl -e report01 > syn_report01.vhdl 2> report01.err; then
  echo "error expected"
  exit 1
fi
grep "(assert note): Assertion violation" report01.err
grep "(assert error): always" report01.err
rm -f syn_report01.vhdl report01.err
clean

echo "Test successful"
