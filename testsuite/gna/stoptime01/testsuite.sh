#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze st.vhdl
elab st

# The first event is after the stop time: it must not be executed.
for t in 0ns 5ns; do
  simulate st --stop-time=$t > st.out
  if grep "event at" st.out; then
    echo "event after the stop time ($t)"
    exit 1
  fi
  grep "simulation stopped by --stop-time @0" st.out
done

# At the stop time: executed.
for t in 10ns 15ns; do
  simulate st --stop-time=$t > st.out
  grep "event at 10 ns" st.out
  if grep "event at 20 ns" st.out; then
    echo "event after the stop time ($t)"
    exit 1
  fi
done

rm -f st.out
clean

echo "Test successful"
