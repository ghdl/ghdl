#! /bin/sh

. ../../testenv.sh

# The name of the library must be displayed, not the text around 'work'.
if "$GHDL" -a $GHDL_FLAGS --work=a_long_library_name repro.vhdl 2> repro.err; then
  echo "error expected"
  exit 1
fi

head -n 1 repro.err > repro.out
grep 'unit "missing_pkg" not found in library "a_long_library_name"' repro.out \
  || { cat repro.err; exit 1; }

clean a_long_library_name
rm -f repro.err repro.out

echo "Test successful"
