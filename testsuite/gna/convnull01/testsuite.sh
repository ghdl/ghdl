#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze convnull01.vhdl
elab_simulate convnull01

analyze inertlen01.vhdl
elab_simulate_failure inertlen01

if ghdl_is_preelaboration; then
  "$GHDL" --elab-run --std=08 --interp convnull01
  if "$GHDL" --elab-run --std=08 --interp inertlen01 > inertlen01.out 2>&1; then
    exit 1
  fi
  cat inertlen01.out
  grep "mismatching vector length" inertlen01.out
  rm -f inertlen01.out
fi

clean

echo "Test successful"
