#! /bin/sh

. ../../testenv.sh

analyze wavetime01.vhdl
elab_simulate wavetime01
analyze_failure wavetime02.vhdl

clean

echo "Test successful"
