#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze confspec01.vhdl
elab_simulate confspec01

analyze confspec02.vhdl
elab_failure confspec02

analyze confspec03.vhdl
elab_simulate confspec03_cfg

# The default binding is still an error.
elab_failure confspec03

clean

echo "Test successful"
