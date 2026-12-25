#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze pslclk01.vhdl tb_pslclk01.vhdl
elab_simulate tb_pslclk01 --assert-level=error
clean

synth_only pslclk01

#  Not an edge.
synth_failure err01.vhdl -e
synth_failure err02.vhdl -e 2>&1 | tee err02.log
if ! grep -q "clock is not an edge" err02.log; then
  echo "clock error expected"
  exit 1
fi
rm -f err02.log

echo "Test successful"
