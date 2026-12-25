#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
analyze strix01.vhdl
elab_simulate strix01 > strix01.out
grep -q "4305050" strix01.out
if "$GHDL" --version | grep -q "JIT code generator"; then
  elab_simulate --interp strix01 > strix01.out
  grep -q "4305050" strix01.out
fi

analyze_failure strix02.vhdl

rm -f *.out
clean

echo "Test successful"
