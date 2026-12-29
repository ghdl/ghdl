#! /bin/sh

. ../../testenv.sh

analyze rangechoice01.vhdl
elab_simulate rangechoice01
elab_simulate rangechoice01 -grows=3

clean

echo "Test successful"
