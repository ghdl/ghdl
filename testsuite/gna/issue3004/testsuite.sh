#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze gen.vhdl ginst.vhdl pkginst.vhdl ent.vhdl tb.vhdl
elab_simulate tb

for ext in ghw:--wave=tb.ghw vcd:--vcd=tb.vcd fst:--fst=tb.fst; do
  if ghdl_has_feature tb ${ext%%:*}; then
    simulate tb ${ext#*:}
  fi
done

if ghdl_has_feature tb ghw; then
  #  The types must have the bounds of their own instance.
  ghw_diff tb
fi

rm -f tb.ghw tb.vcd tb.fst tb.txt
clean

echo "Test successful"
