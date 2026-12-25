#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS="--std=08 -frelaxed"

# Processes of an entity with interface subprograms.
if ghdl_is_preelaboration; then
  analyze tb.vhdl
  elab_simulate tb

  clean
fi

echo "Test successful"
