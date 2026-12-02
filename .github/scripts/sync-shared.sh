#!/bin/bash
# Copy the shared CI files (.github/shared-paths.list) from a source ref onto a
# new branch off origin/master. Never commits or pushes: review, then commit.
#
#   sync-shared.sh <source-ref>          e.g. origin/pr/ci-bfb-cpu, upstream/develop
#   sync-shared.sh --check <source-ref>  report differences only (drift check)
set -euo pipefail

# Whole body in a function: bash parses it before running, so switching
# branches (which can change this file) cannot affect the running script.
main() {
  local check=false src list raw paths p rc branch
  if [[ ${1:-} == --check ]]; then check=true; shift; fi
  src=${1:?usage: sync-shared.sh [--check] <source-ref>}
  list=.github/shared-paths.list

  cd "$(git rev-parse --show-toplevel)"
  git fetch -q origin
  git remote get-url upstream >/dev/null 2>&1 && git fetch -q upstream
  git rev-parse -q --verify "$src^{commit}" >/dev/null || { echo "unknown ref: $src" >&2; exit 1; }

  # List comes from origin/master; before it lands there, use the local copy.
  if git cat-file -e "origin/master:$list" 2>/dev/null; then
    raw=$(git show "origin/master:$list")
  else
    raw=$(cat "$list"); echo "note: $list not on origin/master yet, using local copy"
  fi
  paths=$(sed -e 's/#.*//' -e '/^[[:space:]]*$/d' <<<"$raw")

  if $check; then
    rc=0
    for p in $paths; do
      if ! git cat-file -e "$src:$p" 2>/dev/null; then echo "absent in $src: $p"; continue; fi
      if ! git diff --quiet origin/master "$src" -- "$p"; then echo "differs: $p"; rc=1; fi
    done
    [[ $rc == 0 ]] && echo "shared files match $src"
    exit $rc
  fi

  [[ -z $(git status --porcelain) ]] || { echo "working tree not clean" >&2; exit 1; }
  branch="sync/$(echo "$src" | tr '/' '-')-$(date +%Y%m%d)"
  git switch -q -c "$branch" origin/master
  for p in $paths; do
    if git cat-file -e "$src:$p" 2>/dev/null; then
      git rm -rq --ignore-unmatch -- "$p"
      git checkout "$src" -- "$p"
    else
      echo "skipped (absent in $src): $p"
    fi
  done
  echo "On $branch. Changes staged, nothing committed:"
  git diff --cached --stat
}

main "$@"
