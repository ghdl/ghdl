#! /bin/sh

. ../../testenv.sh

for std in 93 08; do
  GHDL_STD_FLAGS=--std=$std
  analyze conv.vhdl
  elab_simulate conv
  clean
done

echo "Test successful"
