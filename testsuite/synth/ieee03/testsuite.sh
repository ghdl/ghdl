#! /bin/sh

. ../../testenv.sh

check()
{
  analyze $1.vhdl tb_$1.vhdl
  elab_simulate tb_$1 --ieee-asserts=disable
  clean

  synth $1.vhdl -e $1 > syn_$1.vhdl
  analyze syn_$1.vhdl tb_$1.vhdl
  elab_simulate tb_$1 --ieee-asserts=disable
  clean
}

GHDL_STD_FLAGS=--std=08
check nstd
check nbit

GHDL_STD_FLAGS="--std=08 -fsynopsys"
check arith

echo "Test successful"
