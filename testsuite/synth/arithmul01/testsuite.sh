#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS="--std=08 -fsynopsys"
analyze arithmul01.vhdl
elab_simulate arithmul01
clean

synth arithmul01.vhdl -e arithmul01 > syn_arithmul01.vhdl
rm -f syn_arithmul01.vhdl

echo "Test successful"
