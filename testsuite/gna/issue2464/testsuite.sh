#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=19

#  Nonobject alias of a mode view.
analyze alias_view.vhdl
elab_simulate alias_view

clean

echo "Test successful"
