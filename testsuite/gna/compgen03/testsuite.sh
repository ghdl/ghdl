#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

# Entities with interface types need static elaboration.
if ghdl_is_preelaboration; then
  analyze bnd.vhdl
  elab_simulate bnd_cfg

  analyze_failure bnderr.vhdl

  clean
fi

echo "Test successful"
