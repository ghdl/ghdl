#! /bin/sh

. ../../testenv.sh

synth --out=verilog cmp.vhdl -e > syn_cmp.v

fgrep -q "31'b0000000000000000001000000000000" syn_cmp.v

echo "Test successful"
