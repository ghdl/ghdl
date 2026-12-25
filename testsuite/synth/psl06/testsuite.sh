#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

synth --formal never1.vhdl -e never1 > syn_never1.vhdl
analyze syn_never1.vhdl tb_never1.vhdl
elab_simulate tb_never1 > never1.out 2>&1
#  The signals of the netlist are not yet set during the initialization.
if grep "assertion error" never1.out | grep -v "@0ms"; then
  echo "unexpected failure"
  exit 1
fi
rm -f syn_never1.vhdl never1.out

clean

echo "Test successful"
