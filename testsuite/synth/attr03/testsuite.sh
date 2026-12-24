#! /bin/sh

. ../../testenv.sh

# An attribute used both in the entity and in the architecture must be declared
# only once.
synth attr_sub.vhdl -e attr_sub > syn_attr_sub.vhdl
if [ $(grep -c 'attribute .* of s' syn_attr_sub.vhdl) -ne 3 ]; then
    cat syn_attr_sub.vhdl
    exit 1
fi
analyze syn_attr_sub.vhdl
clean

rm -f syn_attr_sub.vhdl

echo "Test successful"
