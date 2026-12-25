#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

#  At time 0, the netlist is not yet stable.
opts="--assert-level=error --asserts=disable-at-0"

for t in abort1 abort2; do
  synth $t.vhdl -e $t > syn_$t.vhdl
  for f in $t.vhdl syn_$t.vhdl; do
    analyze $f tb_$t.vhdl
    elab_simulate tb_$t $opts
    elab_simulate_failure tb_$t -gfail=true $opts
    clean
  done
done

echo "Test successful"
