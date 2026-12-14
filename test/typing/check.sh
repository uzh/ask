#!/bin/sh
# Compiles fixture.ml against ask, then every case given as an argument. Each
# case must fail to compile, with an error that contains the substring its
# first line names: "(* expect: <substring> *)". A case that compiles, or fails
# for another reason, fails the check, so a case can't pass by accident.
set -eu
# CI forces colours, and their escape codes would break the grep below.
export OCAML_COLOR=never
objs=$1
shift
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
# Prints the compiler's messages; whether it compiled shows in the .cmo.
compile() {
  ocamlfind ocamlc -package veins,caqti,caqti-lwt,lwt,uuidm,ptime,re,base64,logs \
    -I "$objs" -I "$out" -c -o "$out/$(basename "$1" .ml)" "$1" 2>&1 \
    | grep -v 'ocamlfind: \[WARNING\]' || true
}
cp fixture.ml "$out/fixture.ml"
output=$(compile "$out/fixture.ml")
[ -f "$out/fixture.cmo" ] || { echo "fixture.ml doesn't compile:"; echo "$output"; exit 1; }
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
