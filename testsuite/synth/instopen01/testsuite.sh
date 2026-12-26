#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

for keep in yes no; do
  GHDL_SYNTH_FLAGS=--keep-hierarchy=$keep
  synth_only instopen01
  synth_only instopen02
done

synth_failure --std=08 err1.vhdl -e 2> err1.err
cat err1.err
grep -q "cannot synthesize conversion from float" err1.err
rm -f err1.err

echo "Test successful"
