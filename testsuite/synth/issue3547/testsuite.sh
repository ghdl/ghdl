#! /bin/sh

. ../../testenv.sh

GHDL_STD_FLAGS="--std=08"

synth_only literal_count_expr

echo "Test successful"
