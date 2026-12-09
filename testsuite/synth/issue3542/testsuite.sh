#! /bin/sh

. ../../testenv.sh

for t in rs; do
    synth_tb $t
done

clean

echo "Test successful"
