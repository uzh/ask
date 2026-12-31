#!/bin/sh
# Compiles a fixture against the libraries, then each case:
#
#   check.sh [-package <installed package>] <fixture.ml> <objs dir>... -- <case.ml>...
#
# Each case must fail to compile with an error containing the substring its
# first line names: "(* expect: <substring> *)". A case that compiles, or fails
# for another reason, fails the check.
set -eu
# CI forces colours, whose escape codes would break the grep below.
export OCAML_COLOR=never
packages=veins,caqti,caqti-lwt,lwt,uuidm,ptime,re,base64,logs
if [ "$1" = "-package" ]; then
  packages=$2,$packages
  shift 2
fi
fixture=$1
shift
includes=""
while [ "$1" != "--" ]; do
  includes="$includes -I $1"
  shift
done
shift
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
# Prints the compiler's messages; whether it compiled shows in the .cmo.
compile() {
  # $includes is split into words on purpose.
  # shellcheck disable=SC2086
  ocamlfind ocamlc -package "$packages" \
    $includes -I "$out" -c -o "$out/$(basename "$1" .ml)" "$1" 2>&1 \
    | grep -v 'ocamlfind: \[WARNING\]' || true
}
fixture_name=$(basename "$fixture" .ml)
cp "$fixture" "$out/$fixture_name.ml"
output=$(compile "$out/$fixture_name.ml")
[ -f "$out/$fixture_name.cmo" ] || { echo "$fixture_name.ml doesn't compile:"; echo "$output"; exit 1; }
failed=0
for case in "$@"; do
  name=$(basename "$case" .ml)
  expect=$(sed -n '1s/^(\* expect: \(.*\) \*)$/\1/p' "$case")
  if [ -z "$expect" ]; then
    echo "FAIL $name: the first line must be (* expect: <substring> *)"
    failed=1
    continue
  fi
  cp "$case" "$out/$name.ml"
  output=$(compile "$out/$name.ml")
  if [ -f "$out/$name.cmo" ]; then
    echo "FAIL $name: compiled, but it must fail with: $expect"
    failed=1
  elif echo "$output" | grep -qF -e "$expect"; then
    echo "ok   $name"
  else
    echo "FAIL $name: unexpected error:"
    echo "$output"
    failed=1
  fi
done
exit $failed
