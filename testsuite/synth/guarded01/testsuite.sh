#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

# Not supported (and in particular not ignored).
for f in guarded01 guarded02; do
  synth_failure $GHDL_STD_FLAGS $f.vhdl -e 2> $f.err
  cat $f.err
  grep -q "not supported by synthesis" $f.err
  if grep "Bug occurred" $f.err; then
    exit 1
  fi
  rm -f $f.err
done

for keep in yes no; do
  GHDL_SYNTH_FLAGS=--keep-hierarchy=$keep
  synth_tb guarded03
done

echo "Test successful"
