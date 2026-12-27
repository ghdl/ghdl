#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS=--std=08

# Errors in the loops of a process without sensitivity list, which must not
# hang nor crash.
for i in 1 2 3 4 5 6; do
  synth_failure e$i.vhdl -e e$i
done

synth ok.vhdl -e ok > syn_ok.vhdl
rm -f syn_ok.vhdl

# No limit in simulation.
analyze simloop.vhdl
elab_simulate simloop
if "$GHDL" --version | grep -q "JIT code generator"; then
  elab_simulate --interp simloop
fi

clean

echo "Test successful"
