#! /bin/sh

. ../../testenv.sh

#  Like synth_tb, but without the messages of the ieee packages (truncated
#  integers).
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
check nbit01
check nstd01

GHDL_STD_FLAGS="--std=08 -fsynopsys"
for t in arith01 slv_unsigned slv_signed; do
  check $t
done

echo "Test successful"
