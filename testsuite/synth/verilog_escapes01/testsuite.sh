#! /bin/sh

. ../../testenv.sh

# An extended identifier is an escaped identifier in Verilog: it is written
# as a backslash, the name and a terminating white space.
synth --out=verilog ext_port.vhdl -e > syn_ext_port.v
grep -F '.\report (' syn_ext_port.v

# The double quotes of an attribute value must be escaped.
synth --out=verilog attr_quote.vhdl -e > syn_attr_quote.v
grep -F '\"FORCED IF ASYNCHRONOUS\"' syn_attr_quote.v

clean

echo "Test successful"
