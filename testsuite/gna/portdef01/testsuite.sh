#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
for t in portdef01 portdef02; do
  analyze $t.vhdl
  elab_simulate $t
done

clean

echo "Test successful"
