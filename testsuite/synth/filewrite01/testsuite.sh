#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

#  An error (and not a crash) for values that aren't static.
for t in filewrite01 filewrite03; do
  if "$GHDL" --synth $GHDL_STD_FLAGS $t.vhdl -e $t 2> $t.err; then
    echo "error expected"
    exit 1
  fi
  cat $t.err
  grep -q 'value of parameter "value" of .* must be static' $t.err || exit 1
done

#  Static values are allowed.
synth filewrite02.vhdl -e filewrite02 > syn_filewrite02.vhdl

rm -f filewrite0?.err filewrite0?.txt filewrite0?.bin
clean

echo "Test successful"
