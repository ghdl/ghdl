#! /bin/sh

. ../../testenv.sh

analyze test.vhdl
elab test

simulate test --disp-sensitivity > test.out
# The name of the processes must be displayed.
if ! grep -q "wakeup .*p1" test.out || ! grep -q "driven .*p2" test.out; then
  cat test.out
  exit 1
fi
if grep -q '??' test.out; then
  cat test.out
  exit 1
fi

rm -f test.out
clean

echo "Test successful"
