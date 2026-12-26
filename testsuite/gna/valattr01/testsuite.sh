#! /bin/sh

. ../../testenv.sh

analyze valattr01.vhdl
elab_simulate valattr01 -gn=-3
elab_simulate_failure valattr01 -gn=2

clean

echo "Test successful"
