#! /bin/sh

. ../../testenv.sh

for std in 93 08; do
  export GHDL_STD_FLAGS=--std=$std
  analyze lastvalue01.vhdl
  elab_simulate lastvalue01
  if "$GHDL" --version | grep -q "JIT code generator"; then
    "$GHDL" --elab-run $GHDL_STD_FLAGS --interp lastvalue01
  fi
  clean
done

echo "Test successful"
