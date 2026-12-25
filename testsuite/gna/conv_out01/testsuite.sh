#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
for t in conv_out01 conv_out02; do
  analyze $t.vhdl
  elab_simulate $t
done

analyze_failure err01.vhdl

clean

echo "Test successful"
