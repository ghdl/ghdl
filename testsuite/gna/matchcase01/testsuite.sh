#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
for t in matchscalar matchbit; do
  analyze $t.vhdl
  elab_simulate $t

  if "$GHDL" --version | grep -q "JIT code generator"; then
    "$GHDL" --elab-run $GHDL_STD_FLAGS --interp $t
  fi
done

analyze_failure matcherr.vhdl

clean

echo "Test successful"
