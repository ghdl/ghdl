#! /bin/sh

. ../../testenv.sh

synth_tb neg

#  Same constant in verilog.
synth --out=verilog neg.vhdl -e neg > syn_neg.v
grep -q "40'b1111111111111111111111111111111111111011" syn_neg.v
if grep -q "40'b0000000011111111111111111111111111111011" syn_neg.v; then
  echo "negative constant is not sign extended"
  exit 1
fi
rm -f syn_neg.v
clean

echo "Test successful"
