#! /bin/sh

. ../../testenv.sh

synth_tb inout_slice

synth --out=verilog inout_slice.vhdl -e > syn_inout_slice.v
fgrep -q '.pad(data[0])' syn_inout_slice.v
fgrep -q '.pad(data[1])' syn_inout_slice.v

rm -f syn_inout_slice.v
clean

echo "Test successful"
