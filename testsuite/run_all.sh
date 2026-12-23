#!/bin/bash
set -e

TESTS=`dirname $0`
OUT="${1:-${TMPDIR:-/tmp}/proto}"
FAILS=0

build_and_run() {
  local dir=$1
  local build=(gprbuild -q -P "$TESTS"/../gnat/test.gpr -XDIR="$OUT")
  if [ -f "$dir/main.adb" ]; then
    "${build[@]}" main.adb || return 1
    local exe="$OUT/main"
    if [[ $exe != /* ]]; then exe="$PWD/$exe"; fi
    (cd "$dir" && "$exe")
  else
    "${build[@]}"
  fi
}

for J in "$TESTS"/*; do
  if [ -d $J ] ; then
    rm -rf $OUT; mkdir -p $OUT
    PATH="$TESTS/../.objs/compiler/":$PATH \
        protoc -I$J --ada_out="$OUT" $J/*.proto
    cp $J/*.ad[sb] "$OUT"
    if ! build_and_run "$J"; then
       echo $J FAILS
       FAILS=1
    else
       echo $J OK
    fi
  fi
done

exit $FAILS
