#! /bin/sh

. ../../testenv.sh

analyze ent.vhdl top.vhdl
elab top

if c_compiler_is_available && ghdl_has_feature top vpi; then
  $GHDL --vpi-compile -v $CC -c vpi1.c
  $GHDL --vpi-link -v $CC -o vpi1.vpi vpi1.o

  add_vpi_path

  simulate top --vpi=./vpi1.vpi | grep -v "VPI module" > top.out
  diff_nocr top.ref top.out

  rm -f vpi1.vpi vpi1.o top.out
fi
clean

echo "Test successful"
