#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze pk.vhdl top.vhdl
elab_simulate_failure top 2>&1 | tee top.log
grep "division by 0" top.log

# The call stack gives the file and the line of each frame.  Only checked with
# mcode and llvm-jit, not on Windows, and not with llvm-jit on macOS.
backends="mcode JIT|LLVM JIT"
if [ "$(uname)" = "Darwin" ]; then
    backends="mcode JIT"
fi
if [ "$OS" != "Windows_NT" ] && \
   "$GHDL" --version | grep -E "$backends" > /dev/null; then
    grep "work.p.f at pk.vhdl:7" top.log
    grep "work.top(a).P0 at top.vhdl:9" top.log
fi

rm -f top.log
clean

echo "Test successful"
