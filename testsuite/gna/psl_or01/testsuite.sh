#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

# 'or' of two sequences, and logical operators after parentheses.
analyze psl_or01.vhdl
elab_simulate psl_or01 > psl_or01.log 2>&1
for s in s1 s2; do
  test "$(grep -c "@85ns:.*$s\$" psl_or01.log)" -eq 1
  test "$(grep -c "@105ns:.*$s\$" psl_or01.log)" -eq 1
  test "$(grep -c "$s\$" psl_or01.log)" -eq 2
done
if grep -q ":error" psl_or01.log; then
  exit 1
fi
rm -f psl_or01.log

# No crash.
analyze_failure err1.vhdl

clean

echo "Test successful"
