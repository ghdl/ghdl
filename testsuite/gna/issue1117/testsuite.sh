#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze ent.vhdl
elab_simulate ent '-gg=x"8000_0010"' -gexp=16 -gv=101 -gvlen=3
elab_simulate ent '-gg=X"8000_00aB"' -gexp=171 '-gv=x"5a"' -gvlen=8
elab_simulate ent -gg=10000000000000000000000000000011 -gexp=3 \
 '-gv=o"17"' -gvlen=6 '-gn=b"0101_1100"' -gnexp=01011100
elab_simulate ent '-gg=x"8000_0010"' -gexp=16 -gn=XX01UU10 -gnexp=XX01UU10

# Incorrect length.
elab_simulate_failure ent '-gg=x"80"' -gexp=0

clean

echo "Test successful"
