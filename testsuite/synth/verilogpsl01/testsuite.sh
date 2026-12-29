#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
synth --out=verilog checks.vhdl -e checks > syn_checks.v

#  The PSL directives are checked at the edge of their clock.  Only the
#  assertion which isn't a PSL directive is combinational.
test $(grep -c 'always @\*$' syn_checks.v) -eq 1
test $(grep -c 'always @(negedge clk2)$' syn_checks.v) -ge 1

#  Activating an assertion isn't a failure.
if grep -q 'fatal.*cover' syn_checks.v; then
  exit 1
fi
grep -q 'info("assertion(cover)' syn_checks.v

rm -f syn_checks.v
clean

echo "Test successful"
