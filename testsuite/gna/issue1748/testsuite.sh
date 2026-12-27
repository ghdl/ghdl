#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

analyze -g null_acc.vhdl
elab_simulate_failure -g null_acc > null_acc.out 2>&1
cat null_acc.out
grep "NULL access dereferenced" null_acc.out
# The process is displayed.
grep "instance: .*null_acc" null_acc.out
# The line comes from the call stack, which is only reliable with mcode and
# llvm-jit, and not checked on Windows nor with llvm-jit on macOS.
backends="mcode JIT|LLVM JIT"
if [ "$(uname)" = "Darwin" ]; then
    backends="mcode JIT"
fi
if [ "$OS" != "Windows_NT" ] && \
   "$GHDL" --version | grep -E "$backends" > /dev/null; then
    grep "null_acc.vhdl:11" null_acc.out
fi

rm -f null_acc.out
clean

echo "Test successful"
