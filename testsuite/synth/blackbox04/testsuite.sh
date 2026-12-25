#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
synth --out=verilog blackbox04.vhdl -e blackbox04 > syn_blackbox04.v
for p in ".depth(5)" ".name(\"xyz\")" ".init(4'b0110)"; do
  if ! grep -qF "$p" syn_blackbox04.v; then
    echo "missing parameter $p"
    exit 1
  fi
done
if grep -q "\.[tf](" syn_blackbox04.v; then
  echo "unexpected parameter"
  exit 1
fi

synth_only blackbox04

echo "Test successful"
