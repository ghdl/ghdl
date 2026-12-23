#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

# Weak operators never fail here.  Strong operators fail if the simulation
# stops before they are satisfied: A is true on the 4th clock edge, B on the
# 6th and on the 8th.
analyze next1.vhdl
while read -r last fails; do
  out=$(elab_simulate next1 -glast=$last 2>&1) || true
  echo "$out"
  n=$(echo "$out" | grep -c "assertion error") || true
  if [ "$n" != "$fails" ]; then
    echo "FAIL: $n failures instead of $fails after $last cycles"
    exit 1
  fi
done <<EOF
3 0
4 4
5 3
6 1
7 1
8 0
20 0
EOF

# The operators must be printed by --reprint.
"$GHDL" --reprint --no-sem $GHDL_STD_FLAGS next2.vhdl > next2_r.vhdl
analyze next2_r.vhdl
grep assert next2_r.vhdl > next2.out
diff next2.ref next2.out

# No crash after the error.
analyze_failure err1.vhdl

rm -f next2_r.vhdl next2.out
clean

echo "Test successful"
