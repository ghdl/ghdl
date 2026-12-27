#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=19

#  Nonobject alias of a mode view.
analyze alias_view.vhdl
elab_simulate alias_view

#  Nonobject aliases of attribute names: homographs, expanded names.
analyze alias_attr.vhdl
elab_simulate alias_attr

#  Mode of every element of an identifier list.
analyze list_mode.vhdl
elab_simulate list_mode

#  Identifier lists of record and array mode view elements.
analyze list_view.vhdl
elab_simulate list_view

analyze list_view_gen.vhdl
elab_simulate list_view_gen

#  Converse of an alias of a converse mode view.
analyze alias_converse.vhdl
elab_simulate alias_converse

#  Converse of a converse mode view name.
analyze converse_converse.vhdl
elab_simulate converse_converse

clean

echo "Test successful"
