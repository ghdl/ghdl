#! /bin/sh

. ../../testenv.sh

analyze sliceassoc01.vhdl
elab_simulate_failure sliceassoc01 > sliceassoc01.err 2>&1
cat sliceassoc01.err
if ! grep "bound check failure" sliceassoc01.err; then
  exit 1
fi
rm -f sliceassoc01.err

clean

echo "Test successful"
