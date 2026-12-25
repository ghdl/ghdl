#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

#  All the verification units must be synthesized, in any order, even if they
#  declare the same names.
for files in "va.psl vb.psl vc.psl vs1.psl vs2.psl" \
             "vs2.psl vs1.psl vc.psl vb.psl va.psl"; do
  synth top.vhdl $files -e top > syn_top.vhdl
  for l in va_l_same va_l_a vb_l_same vb_l_b vc_l_same vc_l_c \
           vs1_l_s1 vs2_l_s2; do
    if [ "$(grep -c "$l: postponed assert" syn_top.vhdl)" != 1 ]; then
      echo "assertion $l not found (or duplicated)"
      exit 1
    fi
  done
  analyze syn_top.vhdl
  clean
done

rm -f syn_top.vhdl

echo "Test successful"
