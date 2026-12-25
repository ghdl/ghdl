#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

tests="gensuspend01"
#  Generic subprograms of entities are supported only with static elaboration.
if ghdl_is_preelaboration; then
  tests="$tests gensuspend02"
fi

for t in $tests; do
  analyze $t.vhdl
  elab_simulate $t
  if "$GHDL" --version | grep -q "JIT code generator"; then
    elab_simulate --interp $t
  fi
done

clean

echo "Test successful"
