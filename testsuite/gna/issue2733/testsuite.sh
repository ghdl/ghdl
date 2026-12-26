#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

check_warnings ()
{
  analyze $1 2> $1.err
  cnt=$(grep -c "constraints don't match" $1.err) || true
  if [ "$cnt" -ne $2 ]; then
    cat $1.err
    echo "incorrect number of warnings for $1"
    exit 1
  fi
  rm -f $1.err
}

check_warnings mwe.vhdl 1
check_warnings conv1955.vhdl 2
check_warnings concat.vhdl 0
elab_simulate concat
elab_simulate_failure mwe

clean

echo "Test successful"
