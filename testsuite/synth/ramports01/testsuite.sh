#! /bin/sh

. ../../testenv.sh

synth_failure --std=08 -frelaxed ramports01.vhdl -e

echo "Test successful"
