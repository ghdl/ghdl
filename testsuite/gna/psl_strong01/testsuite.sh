#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

analyze psl_strong01.vhdl
elab psl_strong01
simulate psl_strong01 > psl_strong01.out 2>&1 || true
cat psl_strong01.out
for l in ev until until_i before seq msg7; do
  test "$(grep -c "strong $l\$" psl_strong01.out)" = 1 || exit 1
done
test "$(grep -c 'psl assertion error' psl_strong01.out)" = 6 || exit 1

rm -f psl_strong01.out
clean

echo "Test successful"
