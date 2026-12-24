#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

# Usage: check N MESSAGE
check ()
{
  elab_simulate_failure bounds -gn=$1 2>&1 | tee bounds.log
  if ! grep -q -F "bound check failure ($2) at bounds.vhdl:$3" bounds.log; then
    echo "incorrect message for $1"
    exit 1
  fi
}

analyze bounds.vhdl

elab_simulate bounds -gn=2

check 1 "length is 3 instead of 2" 23
check 3 "length is 5 instead of 4" 27
check 4 "length is 6 instead of 2" 29
check 5 "length is 7 instead of 8" 31
check 6 "value is 300" 33
check 7 "value is -5" 35
check 8 "value is 308" 37

rm -f bounds.log
clean

echo "Test successful"
