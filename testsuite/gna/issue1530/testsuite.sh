#! /bin/sh

. ../../testenv.sh

# The PSL functions (stable in this test) used to be supported only for
# synthesis.
export GHDL_STD_FLAGS="--std=08 -fpsl"

analyze t.vhd
out=$(elab_simulate t 2>&1)
echo "$out"

# X changes at 12 ns, so the clock edge at 15 ns must be reported.  There is
# no previous value on the first edge (at 5 ns), so it is also reported.
if [ "$(echo "$out" | grep -c "x changed")" != 2 ]; then
  echo "FAIL: exactly two failures are expected"
  exit 1
fi
if ! echo "$out" | grep -q "@15ns.*x changed"; then
  echo "FAIL: failure expected at 15 ns"
  exit 1
fi

clean

echo "Test successful"
