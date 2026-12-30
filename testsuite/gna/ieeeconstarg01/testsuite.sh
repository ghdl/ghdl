#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze ieeeconstarg01.vhdl
elab_simulate ieeeconstarg01

#  The operations of the packages of the LRM are locally static.
analyze static.vhdl minmax.vhdl unsigned.vhdl
elab_simulate static_bit
elab_simulate static_minmax
elab_simulate static_unsigned
analyze_failure -fsynopsys nonstatic.vhdl

clean

echo "Test successful"
