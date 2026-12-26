#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze blkguard01.vhdl
elab_simulate blkguard01 --stop-time=20ns

if "$GHDL" --version | grep -q "JIT code generator"; then
    "$GHDL" --elab-run $GHDL_STD_FLAGS --interp blkguard01 --stop-time=20ns
fi

clean

echo "Test successful"
