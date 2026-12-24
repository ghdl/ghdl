#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=19

#  Nonobject alias of a mode view.
analyze alias_view.vhdl
elab_simulate alias_view

#  Nonobject aliases of attribute names: homographs, expanded names.
analyze alias_attr.vhdl
elab_simulate alias_attr

clean

echo "Test successful"
