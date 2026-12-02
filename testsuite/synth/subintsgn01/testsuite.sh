#! /bin/sh

. ../../testenv.sh

synth_tb subintsgn01
GHDL_SYNTH_FLAGS=--out=vhdl-ieee synth_tb subintsgn01

echo "Test successful"
