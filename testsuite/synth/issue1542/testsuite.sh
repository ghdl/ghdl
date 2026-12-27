#! /bin/sh

. ../../testenv.sh

synth ok.vhdl -e ok > syn_ok.vhdl
synth_failure ent2.vhdl -e ent2

synth --std=08 rec_ok.vhdl -e rec_ok > syn_rec_ok.vhdl
synth_failure --std=08 rec_err.vhdl -e rec_err

echo "Test successful"
