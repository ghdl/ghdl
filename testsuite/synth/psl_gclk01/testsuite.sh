#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

check ()
{
  elab_simulate tb_gclk01 --assert-level=error --asserts=disable-at-0
  elab_simulate_failure tb_gclk01 -gfail=true --assert-level=error --asserts=disable-at-0
  clean
}

analyze gclk01.vhdl tb_gclk01.vhdl
check

synth gclk01.vhdl -e gclk01 > syn_gclk01.vhdl
analyze syn_gclk01.vhdl tb_gclk01.vhdl
check

echo "Test successful"
