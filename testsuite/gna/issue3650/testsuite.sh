#! /bin/sh

. ../../testenv.sh

for std in 93 08; do
    export GHDL_STD_FLAGS=--std=$std
    analyze tb.vhdl
    elab_simulate tb
    clean
done

echo "Test successful"
