#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

for t in board three; do
  synth_tb $t

  synth --out=verilog $t.vhdl -e $t > syn_$t.v
  if grep -q gate_ syn_$t.v; then
    cat syn_$t.v
    exit 1
  fi
  rm -f syn_$t.v
done

echo "Test successful"
