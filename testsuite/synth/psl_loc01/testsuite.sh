#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

#  No gate is located in the internal file of package standard.
synth psl_loc01.vhdl -e psl_loc01 > syn_psl_loc01.vhdl 2> /dev/null
if grep "std_standard" syn_psl_loc01.vhdl; then
  exit 1
fi

clean

echo "Test successful"
