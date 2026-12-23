#! /bin/sh

. ../../testenv.sh

# PSL functions (prev, stable, rose, fell, onehot, onehot0) in simulation.
# The designs compare them with values computed by processes.
export GHDL_STD_FLAGS=--std=08

for t in func1 func2; do
  analyze $t.vhdl
  elab_simulate $t --assert-level=error --psl-report=$t.json
  if grep -q '"status": "failed"' $t.json; then
    echo "FAIL: unexpected failure in $t"
    exit 1
  fi
done

# Each of these assertions is wrong, and must fail.
sed '/^  prev1 :/,$d' func1.vhdl > wrong.head
n=0
while read -r expr; do
  n=$((n + 1))
  {
    cat wrong.head
    echo "  wrong$n : assert always (ok3 -> $expr);"
    echo "end behav;"
  } > wrong.vhdl
  analyze wrong.vhdl
  elab_simulate_failure func1 --assert-level=error
done <<EOF
prev (d) = d
prev (v) = v_p2
stable (d)
stable (v)
stable (s)
not rose (d)
not rose (t)
not fell (d)
not fell (b)
onehot (v)
onehot0 (v)
not onehot (bv)
EOF

# Not supported: must be reported.
if "$GHDL" --version | grep -q "JIT code generator"; then
  analyze err1.vhdl
  if elab_simulate err1; then
    echo "FAIL: error expected for err1"
    exit 1
  fi
else
  analyze_failure err1.vhdl
fi

rm -f wrong.head wrong.vhdl func1.json func2.json
clean

echo "Test successful"
