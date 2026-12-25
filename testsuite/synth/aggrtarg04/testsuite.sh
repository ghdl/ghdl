#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08
synth_tb aggrtarg04

synth_failure aggrtarg05.vhdl -e

clean

echo "Test successful"
