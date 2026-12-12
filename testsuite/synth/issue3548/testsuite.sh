#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
synth_only cannot_fail

fgrep -q -e "--  assert" syn_cannot_fail.vhdl

echo "Test successful"
