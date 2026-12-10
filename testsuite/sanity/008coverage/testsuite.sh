#!/bin/sh

. ../../testenv.sh

if $GHDL help coverage > /dev/null; then
    # Coverage is available
    analyze ecounter.vhdl tb1.vhdl tb2.vhdl

    rm -f coverage-*.json
    
    elab_simulate --coverage tb1

    $GHDL coverage coverage-*.json > tb1.out

    diff_nocr tb1.out tb1.ref

    # tb1 and tb2 each cover lines of ecounter the other does not:
    # merging their results covers all of them, in any order.
    elab_simulate --coverage --coverage-output=tb1.json tb1
    elab_simulate --coverage --coverage-output=tb2.json tb2

    $GHDL coverage tb1.json tb2.json > merge.out
    grep "ecounter.vhdl .* 100.0%" merge.out

    $GHDL coverage tb2.json tb1.json > merge.out
    grep "ecounter.vhdl .* 100.0%" merge.out

    clean
fi

echo "test successful"
