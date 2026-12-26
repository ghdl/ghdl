#! /bin/sh

. ../../testenv.sh

synth ok.vhdl -e ok > syn_ok.vhdl
synth_failure ent2.vhdl -e ent2

echo "Test successful"
