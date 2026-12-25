#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

synth_tb ram01

#  The read register is in another always block than the write, so the write
#  must be non-blocking.
synth --out=verilog ram01.vhdl -e > syn_ram01.v
fgrep -q "mem[wa] <= d;" syn_ram01.v

echo "Test successful"
