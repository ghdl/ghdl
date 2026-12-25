#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze sere01.vhdl
elab_simulate sere01 2>&1 | sed -n 's/.*error): //p' | sort > sere01.out
cat sere01.out
diff_nocr sere01.ref sere01.out

rm -f sere01.out
clean

echo "Test successful"
