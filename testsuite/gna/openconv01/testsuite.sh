#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
for t in conv1 conv2; do
  analyze_failure $t.vhdl 2> $t.log
  cat $t.log
  grep -q "formal associated with open cannot be converted" $t.log
  rm -f $t.log
done

analyze conv3.vhdl
elab_simulate conv3

clean

echo "Test successful"
