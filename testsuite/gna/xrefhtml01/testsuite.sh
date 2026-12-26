#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=08

"$GHDL" --xref-html $GHDL_STD_FLAGS -fpsl xrefhtml01.vhdl
test $(grep -c "assert.*href=.*>ok<" html/xrefhtml01.1.html) -eq 3
rm -rf html

for f in err1 err2; do
    "$GHDL" --xref-html $GHDL_STD_FLAGS $f.vhdl > $f.out 2>&1 || true
    grep "error" $f.out
    if grep "Bug occurred" $f.out; then
        exit 1
    fi
    rm -rf html $f.out
done

clean

echo "Test successful"
