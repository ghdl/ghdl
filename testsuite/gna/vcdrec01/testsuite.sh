#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze vcdrec01.vhdl
elab vcdrec01
simulate vcdrec01 --vcd=vcdrec01.vcd --vcd-nodate
diff_nocr vcdrec01.ref vcdrec01.vcd

if ghdl_has_feature vcdrec01 fst; then
  simulate vcdrec01 --fst=vcdrec01.fst
fi

rm -f vcdrec01.vcd vcdrec01.fst
clean

echo "Test successful"
