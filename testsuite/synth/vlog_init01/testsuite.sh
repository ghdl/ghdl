#! /bin/sh

. ../../testenv.sh

synth --out=verilog vlog_init01.vhdl -e > syn_vlog_init01.v

#  The register (assigned in the always block) must be initialized.
reg=$(sed -n "s/^ *\(n[0-9]*\) <= 4'b0011;.*/\1/p" syn_vlog_init01.v)
test -n "$reg"
grep -q "^ *$reg = 4'b1010;" syn_vlog_init01.v

rm -f syn_vlog_init01.v
clean

echo "Test successful"
