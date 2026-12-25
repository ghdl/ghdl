#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

analyze genpkgport01.vhdl
elab_simulate genpkgport01

clean

echo "Test successful"
