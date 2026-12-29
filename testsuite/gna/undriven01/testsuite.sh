#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
for t in undriven01 undriven02 undriven03; do
  analyze $t.vhdl
  elab_simulate $t
done

clean

echo "Test successful"
