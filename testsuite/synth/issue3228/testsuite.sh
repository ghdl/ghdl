#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

# Interface subprograms, and interface package with subprograms.
for t in ent_func ent_pkg; do
  # Direct simulation of generic types needs static elaboration.
  if ghdl_is_preelaboration; then
    analyze pkgs.vhdl $t.vhdl tb_$t.vhdl
    elab_simulate tb_$t
    clean
  fi

  synth pkgs.vhdl $t.vhdl -e $t > syn_$t.vhdl
  analyze pkgs.vhdl syn_$t.vhdl tb_$t.vhdl
  elab_simulate tb_$t
  clean
done

echo "Test successful"
