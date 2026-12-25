#! /bin/sh

. ../../testenv.sh

#  A static slice of a wrong length as an element of an aggregate whose
#  length is not static: error at run time, but not a crash of the compiler.
export GHDL_STD_FLAGS=--std=08
analyze ovflit01.vhdl
if elab_simulate ovflit01 > ovflit01.log 2>&1; then
  echo "failure expected"
  exit 1
fi
cat ovflit01.log
grep -q "bound check failure" ovflit01.log

rm ovflit01.log
clean

echo "Test successful"
