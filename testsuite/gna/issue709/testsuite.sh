#! /bin/sh

. ../../testenv.sh

analyze div.vhdl
elab_simulate_failure div --stop-time=50ns > div.out 2>&1
cat div.out
grep "division by 0" div.out

# The line comes from the call stack, which is only reliable with mcode and
# llvm-jit, and not checked on Windows nor with llvm-jit on macOS.
backends="mcode JIT|LLVM JIT"
if [ "$(uname)" = "Darwin" ]; then
    backends="mcode JIT"
fi
if [ "$OS" != "Windows_NT" ] && \
   "$GHDL" --version | grep -E "$backends" > /dev/null; then
  grep "div.vhdl:10" div.out
fi

rm -f div.out
clean

echo "Test successful"
