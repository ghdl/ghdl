#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
if ghdl_is_preelaboration; then
  analyze asserts_tb.vhdl
  elab_simulate asserts_tb > asserts_tb.out 2>&1
  cat asserts_tb.out
  grep -q "assertion in an instance" asserts_tb.out
  rm -f asserts_tb.out

  analyze bind.vhdl
  elab_simulate bind
else
  # Not supported without static elaboration, but there must be no crash.
  for f in asserts_tb comp; do
    if analyze $f.vhdl 2> $f.err; then
	elab_simulate $f 2> $f.err || true
    fi
    cat $f.err
    grep -q "with generic types or subprograms is not supported" $f.err
    rm -f $f.err
  done

  # The entity is bound during elaboration.
  analyze bind.vhdl
  if "$GHDL" -e $GHDL_STD_FLAGS bind 2> bind.err; then
    echo "failure expected"
    exit 1
  fi
  cat bind.err
  grep -q "with generic types or subprograms is not supported" bind.err
  rm -f bind.err
fi

clean

echo "Test successful"
