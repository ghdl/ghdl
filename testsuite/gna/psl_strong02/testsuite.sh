#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

analyze psl_strong02.vhdl
elab psl_strong02
simulate psl_strong02 > psl_strong02.out 2>&1 || true
cat psl_strong02.out
test "$(grep -c 'psl assertion error' psl_strong02.out)" = 1 || exit 1
grep -q "strong imp" psl_strong02.out || exit 1

rm -f psl_strong02.out
clean

echo "Test successful"
