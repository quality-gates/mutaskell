#!/usr/bin/env bash
set -euo pipefail

root=$(mktemp -d "${TMPDIR:-/tmp}/dogfood-test.XXXXXX")
trap 'rm -rf "$root"' EXIT
mkdir -p "$root/scripts" "$root/.mutaskell/dogfood.manual"
cp "$(dirname "$0")/dogfood.sh" "$root/scripts/"
cd "$root"
git init -q
echo app/Main.hs > input
echo unrelated > scope-manifest.txt

# An invalid base stops the real runner after rsync and before the Cabal build.
manifest=input
for run in 1 2; do
  status=0
  bash scripts/dogfood.sh "$manifest" missing-base || status=$?
  [[ "$status" == 2 ]]
  reports=(.mutaskell/dogfood.*/sources.txt)
  [[ ${#reports[@]} == 1 ]]
  manifest=${reports[0]}
  cmp input "$manifest"
  [[ -d .mutaskell/dogfood.manual && ! -e .mutaskell/.dogfood-lock ]]
done

mkdir .mutaskell/.dogfood-lock
status=0
bash scripts/dogfood.sh input missing-base || status=$?
[[ "$status" == 1 && -d .mutaskell/.dogfood-lock ]]
cmp input "$manifest"
