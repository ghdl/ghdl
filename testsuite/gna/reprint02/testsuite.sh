#! /bin/sh

. ../../testenv.sh

# The output of reprint and fmt must be valid.
export GHDL_STD_FLAGS=--std=08

analyze reprint02.vhdl
elab_simulate reprint02
clean

for cmd in reprint fmt; do
  "$GHDL" $cmd $GHDL_STD_FLAGS reprint02.vhdl > $cmd.vhdl
  grep -q 'subtype rec is' $cmd.vhdl
  grep -q 'function "+" is new' $cmd.vhdl
  analyze $cmd.vhdl
  elab_simulate reprint02
  clean
  rm -f $cmd.vhdl
done

echo "Test successful"
