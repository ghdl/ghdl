#! /bin/sh

# The installation has to be found if ghdl is started through a symbolic link.

. ../../testenv.sh

ghdl_path=$(command -v "$GHDL")
case "$ghdl_path" in
    /*) ;;
    *) ghdl_path="$PWD/$ghdl_path" ;;
esac

rm -rf links
mkdir links
if ! ln -s "$ghdl_path" links/ghdl || ! [ -L links/ghdl ]; then
    echo "no symbolic links"
    rm -rf links
    exit 0
fi
ln -s ghdl links/ghdl2

for opt in --libghdl-library-path --libghdl-include-dir \
           --vpi-include-dir --vpi-library-dir; do
    ref=$("$ghdl_path" $opt)
    # Relative path, absolute path, link to a link, and through PATH.
    for cmd in links/ghdl "$PWD/links/ghdl" links/ghdl2; do
        res=$("$cmd" $opt)
        if [ "$(cd "$(dirname "$res")" && pwd -P)" != \
             "$(cd "$(dirname "$ref")" && pwd -P)" ]; then
            echo "$cmd $opt: got '$res' instead of '$ref'"
            exit 1
        fi
    done
    res=$(PATH="$PWD/links:$PATH"; ghdl2 $opt)
    test -n "$res"
done

rm -rf links

echo "Test successful"
