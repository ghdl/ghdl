#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze rangeattr01.vhdl
elab_simulate rangeattr01

clean

echo "Test successful"
