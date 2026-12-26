#! /bin/sh

. ../../testenv.sh

# Entity and instance names which are verilog keywords must be escaped.
synth --out=verilog wire.vhdl -e wire > syn_wire.v
grep -F 'module \wire ' syn_wire.v

synth --out=verilog h.vhdl -e h > syn_h.v
grep -F ' \wire  (' syn_h.v
grep -F ' \module  (' syn_h.v

rm -f syn_wire.v syn_h.v

echo "Test successful"
