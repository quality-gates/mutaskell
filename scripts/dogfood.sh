#!/usr/bin/env bash
set -euo pipefail

repo=$(cd "$(dirname "$0")/.." && pwd)
scope_file=${1:-}
diff_base=${2:-}
if [[ $# -gt 2 ]]; then
  echo "Usage: $0 [source-manifest] [diff-base]" >&2
  exit 2
fi
if [[ -n "$scope_file" && "$scope_file" != /* ]]; then
  scope_file="$PWD/$scope_file"
fi
mkdir -p "$repo/.mutaskell"
lock_dir="$repo/.mutaskell/.dogfood-lock"
report=
work=
cleanup() {
  local status=$?
  trap '' INT TERM
  set +e
  if [[ -n "$report" && -n "$work" && -d "$work/.mutaskell" ]]; then
    cp -R "$work/.mutaskell" "$report/run-state" || status=1
  fi
  if [[ -n "$work" ]]; then
    rm -rf "$work" || status=1
  fi
  rmdir "$lock_dir" || status=1
  if [[ -n "$report" ]]; then
    echo "Dogfood evidence: $report"
  fi
  exit "$status"
}
trap '' INT TERM
if ! mkdir "$lock_dir" 2>/dev/null; then
  echo "Cannot acquire dogfood lock: $lock_dir. Check for an active run." >&2
  exit 1
fi
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

# The manifest can belong to the previous report. Save it outside the rsync tree.
if [[ -n "$scope_file" ]]; then
  if [[ ! -f "$scope_file" ]]; then
    echo "Source manifest not found: $scope_file" >&2
    exit 2
  fi
fi
report=$(mktemp -d "$repo/.mutaskell/dogfood.XXXXXX")
if [[ -n "$scope_file" ]]; then
  LC_ALL=C sort -u "$scope_file" > "$report/sources.txt"
fi
touch "$report/.managed"
for stale in "$repo"/.mutaskell/dogfood.??????; do
  [[ "$stale" != "$report" && ! -L "$stale" && -f "$stale/.managed" ]] || continue
  rm -rf "$stale"
done
work=$(mktemp -d "${TMPDIR:-/tmp}/mutaskell-dogfood.XXXXXX")

# Each run gets fresh progress and a private source tree.
rsync -a --exclude='.git' --exclude='dist-newstyle' --exclude='.stack-work' \
  --exclude='.mutaskell' --exclude='.mutants' \
  --exclude='.hpc' --exclude='*.tix' \
  --exclude='.ghc.environment.*' --exclude='cabal.project.local' \
  "$repo/" "$work/"
diff_args=()
if [[ -n "$diff_base" ]]; then
  gitdir=$(git -C "$repo" rev-parse --absolute-git-dir)
  printf 'gitdir: %s\n' "$gitdir" > "$work/.git"
  if ! git -C "$work" rev-parse --verify "${diff_base}^{commit}" >/dev/null 2>&1; then
    echo "Diff base is not available in the private work tree: $diff_base" >&2
    exit 2
  fi
  diff_args=(--git-diff-base "$diff_base" --git-diff-lines)
fi
cd "$work"
if [[ -z "$scope_file" ]]; then
  find src app -type f \( -name '*.hs' -o -name '*.lhs' \) | LC_ALL=C sort > "$report/sources.txt"
fi
if [[ ! -s "$report/sources.txt" ]]; then
  echo 'No production Haskell sources selected.' >&2
  exit 1
fi

# Keep local Fleet-host limits; GitHub's isolated runner can run the full suite.
mutant_timeout=30
project_budget=1800
if [[ "${GITHUB_ACTIONS:-}" == true ]]; then
  mutant_timeout=900
  project_budget=18000
fi

build='cabal build --write-ghc-environment-files=always --enable-tests all test:spec'
test='cabal test --enable-tests spec --test-show-details=direct --test-option=--fail-fast'
$build > "$report/build.log" 2>&1
# Mutating app/Main.hs rebuilds the executable. Keep the evaluator outside that path.
cp "$(cabal list-bin exe:mutaskell)" "$work/dogfood-runner"
printf '{}\n' > "$work/dogfood-config.yaml"

# Reject incomplete generation before paying for a full mutation evaluation.
for source_dir in src app; do
  if grep -q "^$source_dir/" "$report/sources.txt"; then
    "$work/dogfood-runner" "$source_dir" --config "$work/dogfood-config.yaml" \
      "${diff_args[@]}" \
      --dry-run --workers 1 --jobs 1 --timeout "$mutant_timeout" \
      --time-budget "$project_budget"
  fi
done 2>&1 | tee "$report/generation.log"
while IFS= read -r source; do
  if grep -Fq "SKIP $source" "$report/generation.log"; then
    echo "Production mutant generation is incomplete for $source." >&2
    exit 1
  fi
done < "$report/sources.txt"

set +e
"$work/dogfood-runner" . --audit --config "$work/dogfood-config.yaml" \
  "${diff_args[@]}" \
  --only-files "$report/sources.txt" --result-out "$report/counts.txt" \
  --workers 1 --jobs 1 --timeout "$mutant_timeout" --time-budget "$project_budget" \
  --build-cmd "$build" --test-cmd "$test" --min-msi 80 \
  2>&1 | tee "$report/mutation.log"
statuses=("${PIPESTATUS[@]}")
set -e
if [[ "${statuses[0]}" -ne 0 ]]; then
  exit "${statuses[0]}"
fi
if [[ "${statuses[1]}" -ne 0 ]]; then
  exit "${statuses[1]}"
fi

# Project mode can otherwise exit successfully after skipping a bad source or
# stopping early. --only-files retains its progress ledger for this check.
if grep -q '^SKIP ' "$report/mutation.log"; then
  echo 'Production sources were skipped; the mutation gate is incomplete.' >&2
  exit 1
fi
if [[ ! -f .mutaskell/progress ]]; then
  echo 'Missing completion evidence for production mutation testing.' >&2
  exit 1
fi
LC_ALL=C sort -u .mutaskell/progress > "$report/completed.txt"
if ! diff -u "$report/sources.txt" "$report/completed.txt"; then
  echo 'Every production source must finish before the mutation gate can pass.' >&2
  exit 1
fi
if [[ ! -s "$report/counts.txt" ]]; then
  echo 'Missing mutation results.' >&2
  exit 1
fi
echo 'Production Haskell passed the 80% MSI gate.'
