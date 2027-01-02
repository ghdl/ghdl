#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=19

# Tool directives are kept by the commands that display the sources.
$GHDL fmt $GHDL_STD_FLAGS protect.vhdl > protect.out
diff_nocr protect.vhdl protect.out
$GHDL --pp-html $GHDL_STD_FLAGS protect.vhdl > protect.html
grep -q 'protect version = 1' protect.html

rm -f *.out *.html
clean

echo "Test successful"
