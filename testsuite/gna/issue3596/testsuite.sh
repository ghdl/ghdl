#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze repro.vhdl
elab_simulate repro
# The range constraint of the actual must be checked.
elab_simulate_failure repro -gval=256

# Entities with generic types need static elaboration.
if ghdl_is_preelaboration; then
  analyze repro_ent.vhdl
  elab_simulate repro_ent
fi

# The formal is not a generic type.
analyze_failure err_const.vhdl
analyze_failure err_func.vhdl
analyze_failure err_subprg.vhdl

clean

echo "Test successful"
