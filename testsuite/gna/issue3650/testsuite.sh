#! /bin/sh

. ../../testenv.sh

for std in 93 08; do
    export GHDL_STD_FLAGS=--std=$std
    analyze tb.vhdl
    analyze div.vhdl
    analyze mul.vhdl
    elab_simulate tb
    elab_simulate div
    elab_simulate mul
    analyze logic.vhdl
elab_simulate logic

analyze conv.vhdl
elab_simulate conv

clean
done

echo "Test successful"
