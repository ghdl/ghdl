#! /bin/sh

. ../../testenv.sh

#  An error, but not a crash.
GHDL_STD_FLAGS=--std=08
for t in caseexpr condvar aggrtarg ifgen casegen; do
  synth_failure $t.vhdl -e $t 2> $t.err
  cat $t.err
  if grep "Bug occurred" $t.err; then
    exit 1
  fi
  rm -f $t.err
done

echo "Test successful"
