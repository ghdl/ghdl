#! /bin/sh

. ../../testenv.sh

$GHDL -s --std=08 ent.vhdl

echo "Test successful"
