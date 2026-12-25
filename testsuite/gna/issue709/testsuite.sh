#! /bin/sh

. ../../testenv.sh

analyze div.vhdl
elab_simulate_failure div --stop-time=50ns > div.out 2>&1
cat div.out
grep "division by 0" div.out

# The line comes from the call stack, which is only reliable with mcode (llvm-jit
# has no line information), and not on Windows.
if [ "$OS" != "Windows_NT" ] && \
   "$GHDL" --version | grep "mcode JIT" > /dev/null; then
  grep "div.vhdl:10" div.out
fi

rm -f div.out
clean

echo "Test successful"
