#! /bin/sh

. ../../testenv.sh

for std in 93 08; do
  export GHDL_STD_FLAGS=--std=$std
  for t in numstd_int01 numbit_int01; do
    analyze $t.vhdl
    elab_simulate $t --ieee-asserts=disable
  done
  clean
done

echo "Test successful"
