#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze pkg.vhdl tb.vhdl
elab_simulate tb > tb.out 2>&1

grep -q "done" tb.out
# One evaluation for each instance.
for i in 0 1 2; do
  test "$(grep -c "eval $i\$" tb.out)" -eq 1
  test "$(grep -c "add $i\$" tb.out)" -eq 1
done
rm -f tb.out
clean

export GHDL_STD_FLAGS="--std=08 -frelaxed"
analyze relaxed.vhdl
elab_simulate relaxed
clean

echo "Test successful"
