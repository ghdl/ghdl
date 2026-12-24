#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze pkg_in_gen.vhdl
elab_simulate pkg_in_gen

clean

echo "Test successful"
