#! /bin/sh

. ../../testenv.sh

export GHDL_STD_FLAGS=--std=19

# Tool directives are kept by the commands that display the sources.
$GHDL fmt $GHDL_STD_FLAGS protect.vhdl > protect.out
diff_nocr protect.vhdl protect.out
$GHDL --pp-html $GHDL_STD_FLAGS protect.vhdl > protect.html
grep -q 'protect version = 1' protect.html

# Conditional analysis.
analyze cond.vhdl
elab_simulate cond > cond.out
diff_nocr cond_19.ref cond.out

# Nothing is changed in files that are already formatted.
for f in cond units; do
  $GHDL fmt $GHDL_STD_FLAGS $f.vhdl > $f.out
  diff_nocr $f.vhdl $f.out
done
# Directives are indented, but not the skipped text.
for f in fmt.vhdl fmt.ref; do
  $GHDL fmt $GHDL_STD_FLAGS $f > fmt.out
  diff_nocr fmt.ref fmt.out
done
$GHDL --pp-html $GHDL_STD_FLAGS cond.vhdl > cond.html
grep '^<font.*assert' cond.html | grep -q '   42</font>'

# Units are read again from the middle of the file.
analyze units.vhdl
elab_simulate top > units.out
diff_nocr units.ref units.out

# Use -s, as -a displays one more message with some backends.
if $GHDL -s $GHDL_STD_FLAGS -fno-caret-diagnostics errors.vhdl \
  2> errors.out; then
  echo "error expected"
  exit 1
fi
diff_nocr errors.ref errors.out

# `warning and `error.
analyze -fno-caret-diagnostics message.vhdl 2> message.out
# No message when the unit is loaded, and only once by fmt.
echo "load:" >> message.out
$GHDL --elab-run $GHDL_STD_FLAGS message 2>> message.out
echo "fmt:" >> message.out
$GHDL fmt $GHDL_STD_FLAGS -fno-caret-diagnostics message.vhdl \
  > message_fmt.out 2>> message.out
diff_nocr message.vhdl message_fmt.out
if $GHDL -s $GHDL_STD_FLAGS -fno-caret-diagnostics message_err.vhdl \
  2>> message.out; then
  echo "error expected"
  exit 1
fi
diff_nocr message.ref message.out
clean

GHDL_STD_FLAGS=--std=08
analyze cond.vhdl
elab_simulate cond > cond.out
diff_nocr cond_08.ref cond.out
clean

# There are no tool directives before vhdl 2008.
GHDL_STD_FLAGS=--std=93
analyze_failure cond.vhdl

rm -f *.out *.html
clean

echo "Test successful"
