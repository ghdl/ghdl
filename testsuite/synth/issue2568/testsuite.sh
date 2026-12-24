#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

# Both the undriven port and the undriven signal must be read through a
# signal, and not be replaced by X.
synth --out=raw test.vhdl -e test > test.raw
if [ "$(grep -c '\$signal' test.raw)" -ne 2 ]; then
    cat test.raw
    exit 1
fi
rm -f test.raw

echo "Test successful"
