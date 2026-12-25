#! /bin/sh

. ../../testenv.sh

for std in 87 93 08; do
  export GHDL_STD_FLAGS=--std=$std
  analyze nullcat01.vhdl
  elab_simulate nullcat01
  clean
done

echo "Test successful"
