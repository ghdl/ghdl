#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

synth report02.vhdl -e report02 > syn_report02.vhdl
if grep "l_note\|l_warn" syn_report02.vhdl; then
  echo "unexpected assertion"
  exit 1
fi

#  The netlist must fail for the same values as the design.  Ignore the start,
#  as the signals of the netlist are not yet computed.
for f in report02 syn_report02; do
  analyze $f.vhdl tb_report02.vhdl
  for v in 0 1 2 4 7; do
    elab_simulate tb_report02 -gv=$v --assert-level=error --asserts=disable-at-0
  done
  for v in 3 5 6; do
    elab_simulate_failure tb_report02 -gv=$v --assert-level=error --asserts=disable-at-0
  done
  clean
done

synth --no-formal report02.vhdl -e report02 > syn_report02.vhdl
if grep " assert " syn_report02.vhdl; then
  echo "unexpected assertion"
  exit 1
fi

rm -f syn_report02.vhdl

echo "Test successful"
