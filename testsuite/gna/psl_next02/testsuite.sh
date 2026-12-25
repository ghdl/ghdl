#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08
analyze next02.vhdl
elab_simulate next02 2>&1 | sed -n 's/.*error): //p' | sort > next02.out

cat > next02.ref <<EOF
p0 1
p0 4
p0 7
p1 4
p1 7
p2 4
p2 7
p3 1
p3 4
p3 7
p4 1
EOF
diff_nocr next02.ref next02.out

rm -f next02.out next02.ref
clean

echo "Test successful"
