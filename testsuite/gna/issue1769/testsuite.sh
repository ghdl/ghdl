#! /bin/sh

. ../../testenv.sh

analyze repro.vhdl
elab repro

if ghdl_has_feature repro ghw; then
  # The times in the file must not depend on the time resolution.
  # Without static elaboration, the option is not supported and the resolution
  # is always fs.
  if ghdl_is_preelaboration; then
    all_res="fs ps"
  else
    all_res="default"
    if "$GHDL" -r --time-resolution=ps repro; then
      echo "failure expected"
      exit 1
    fi
  fi
  for res in $all_res; do
    if [ $res = default ]; then
      opt=
    else
      opt=--time-resolution=$res
    fi
    simulate $opt repro --wave=repro-$res.ghw
    $GHWDUMP -s repro-$res.ghw | grep "^Time is" > repro-$res.txt
    grep "^Time is 3000000 fs" repro-$res.txt
    grep "^Time is 8000000 fs" repro-$res.txt
  done
  rm -f repro-*.ghw repro-*.txt
fi

if ghdl_has_feature repro ghw && ghdl_is_preelaboration; then
  # Both cannot be used at the same time, but there must be no crash.
  simulate_failure repro --wave=repro.ghw --fst=repro.fst 2>&1 | \
      tee repro.err
  grep "cannot be used together" repro.err
  rm -f repro.ghw repro.fst repro.err
fi

clean

echo "Test successful"
