#! /bin/sh

. ../../testenv.sh

# Inout ports whose type is an array or a record with nested elements.
analyze pkg.vhdl ent.vhdl tb_ent.vhdl
elab_simulate tb_ent
clean

synth pkg.vhdl ent.vhdl -e ent > syn_ent.vhdl
analyze pkg.vhdl syn_ent.vhdl tb_ent.vhdl
elab_simulate tb_ent
clean

echo "Test successful"
