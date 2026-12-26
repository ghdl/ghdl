#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

#  The expected values must also be those of the simulation.
analyze cmparr01.vhdl tb_cmparr01.vhdl
elab_simulate tb_cmparr01 --assert-level=error
clean

synth_tb cmparr01

#  Not handled, but not a crash.
if synth err01.vhdl -e err01 > syn_err01.vhdl 2> err01.err; then
  echo "error expected"
  exit 1
fi
grep "err01.vhdl:10:.*unhandled comparison of arrays" err01.err
rm -f syn_err01.vhdl err01.err
clean

echo "Test successful"
