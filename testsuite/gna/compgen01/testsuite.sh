#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

# Components with interface types and subprograms need static elaboration.
if ghdl_is_preelaboration; then
  analyze subs.vhdl

  for f in tb cfg ex nest op; do
    analyze $f.vhdl
    elab_simulate $f
  done
  elab_simulate cfg2

  # No RTI for macro-expanded components.
  elab_simulate nest --disp-tree=port > nest.out
  rm -f nest.out

  # Profile mismatch, no default.
  for f in err1 err2; do
    analyze $f.vhdl
    elab_failure $f
  done

  clean
fi

echo "Test successful"
