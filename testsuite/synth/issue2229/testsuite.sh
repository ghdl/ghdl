#! /bin/sh

. ../../testenv.sh

# The simulation reads the code between the metacomments, the synthesis skips
# it, so the two results differ.
analyze rtl_synth.vhdl tb_rtl_synth_sim.vhdl
elab_simulate tb_rtl_synth_sim
clean

synth rtl_synth.vhdl -e rtl_synth > syn_rtl_synth.vhdl
analyze syn_rtl_synth.vhdl tb_rtl_synth_syn.vhdl
elab_simulate tb_rtl_synth_syn
clean

echo "Test successful"
