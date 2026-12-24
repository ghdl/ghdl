#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

# Interface packages with interface types and subprograms.
analyze pkgs.vhdl
for i in 1 2 3; do
  analyze e$i.vhdl
  elab_simulate tb$i
done

# Interface subprograms called with associations by name.
analyze subprg.vhdl
elab_simulate tb_subprg

clean

echo "Test successful"
