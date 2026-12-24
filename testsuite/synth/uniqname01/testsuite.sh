#! /bin/sh

. ../../testenv.sh

for t in n1e two; do
  synth_tb $t
done

# In verilog too, a net must be declared only once.
for t in n1e two; do
  synth --out=verilog $t.vhdl -e $t > syn_$t.v
  dup=$(sed -n 's/.*wire \([a-z0-9_]*\);/\1/p' syn_$t.v | sort | uniq -d)
  if [ -n "$dup" ]; then
    cat syn_$t.v
    echo "duplicated names: $dup"
    exit 1
  fi
done

echo "Test successful"
