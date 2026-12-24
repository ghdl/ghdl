#! /bin/sh

. ../../testenv.sh

analyze div.vhdl
elab_simulate_failure div --stop-time=50ns > div.out 2>&1
cat div.out
grep "division by 0" div.out

# Do not check the line if the backend cannot display it.
if ghdl_is_preelaboration; then
  grep "div.vhdl:10" div.out
fi

rm -f div.out
clean

echo "Test successful"
