#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=19

# TOOL_TYPE is SIMULATION for analysis.
analyze tooltype.vhdl tb_tooltype.vhdl
elab_simulate tb_tooltype

# It is SYNTHESIS for synthesis, from the library or from the file.
synth tooltype > syn_tooltype_lib.vhdl
clean
synth tooltype.vhdl -e tooltype > syn_tooltype.vhdl
for f in syn_tooltype_lib syn_tooltype; do
  analyze $f.vhdl tb_tooltype.vhdl
  elab_simulate tb_tooltype -gexpected=10
  clean
done

# A warning selected only for synthesis is displayed, but the directives after
# the units are not read.
analyze loaded.vhdl
"$GHDL" --synth $GHDL_STD_FLAGS -fno-caret-diagnostics loaded \
  > syn_loaded.vhdl 2> loaded.out
diff_nocr loaded.ref loaded.out
clean

rm -f *.out

echo "Test successful"
