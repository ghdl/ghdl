#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze matrix.vhdl
elab_simulate matrix

if "$GHDL" --version | grep -q "JIT code generator"; then
  "$GHDL" --elab-run $GHDL_STD_FLAGS --interp matrix
fi

#  The generics of the actual package don't match.
if elab_simulate matrix -gsize=5; then
  echo "mismatch not detected"
  exit 1
fi

analyze_failure state.vhdl

clean

echo "Test successful"
