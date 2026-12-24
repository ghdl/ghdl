#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

# Interface packages with interface types and subprograms.
analyze pkgs.vhdl
# Entities with interface types, interface subprograms or macro-expanded
# interface packages need static elaboration.
if ghdl_is_preelaboration; then
  for i in 1 2 3; do
    analyze e$i.vhdl
    elab_simulate tb$i
  done

  # Interface subprograms called with associations by name.
  analyze subprg.vhdl
  elab_simulate tb_subprg
fi

# Alias of a package instance.
analyze alias1.vhdl
elab_simulate alias1
if ghdl_is_preelaboration; then
  analyze alias3.vhdl
  elab_simulate alias3
fi
analyze_failure alias2.vhdl

clean

echo "Test successful"
