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

#  Conformance of parameters with a converse mode view.  Only checked, because
#  code generation does not support mode views of subprogram parameters.
$GHDL -s --std=19 converse_param.vhdl
if $GHDL -s --std=19 converse_param_err.vhdl; then
  echo "failure expected"
  exit 1
fi

#  Ownership of the subtype indication of a mode view indication.
if $GHDL --version | grep -q mcode; then
  analyze --check-ast view_subtype.vhdl
else
  analyze view_subtype.vhdl
fi
elab_simulate view_subtype

clean

echo "Test successful"
