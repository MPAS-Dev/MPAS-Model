#!/bin/bash
# Build a PRtest-* branch for an upstream MPAS-Dev/MPAS-Model PR:
# upstream develop + CI overlay from origin/master + the PR's commits.
# Never pushes. Re-run to rebuild after the PR changes.
#
#   mk-prtest.sh <PR number> [short-name]
set -euo pipefail

# Whole body in a function: bash parses it before running, so switching
# branches (which can change this file) cannot affect the running script.
main() {
  local pr name head base commits
  pr=${1:?usage: mk-prtest.sh <PR number> [short-name]}
  name=PRtest-${2:-$pr}

  cd "$(git rev-parse --show-toplevel)"
  git remote get-url upstream >/dev/null 2>&1 || {
    echo "add the upstream remote first:" >&2
    echo "  git remote add upstream https://github.com/MPAS-Dev/MPAS-Model.git" >&2; exit 1; }
  [[ -z $(git status --porcelain) ]] || { echo "working tree not clean" >&2; exit 1; }

  git fetch -q origin master
  git fetch -q upstream develop "pull/$pr/head:refs/prtest/$pr" --force
  head=refs/prtest/$pr
  base=$(git merge-base "$head" upstream/develop)

  git switch -q -C "$name" upstream/develop
  git checkout origin/master -- .github tests
  git commit -q -m "ci: overlay CI for $name"

  mapfile -t commits < <(git rev-list --reverse --no-merges "$base..$head")
  (( ${#commits[@]} )) || { echo "PR #$pr has no commits beyond develop" >&2; exit 1; }
  if ! git cherry-pick "${commits[@]}"; then
    echo "Conflict while applying PR #$pr. Resolve and 'git cherry-pick --continue', or abort." >&2
    exit 1
  fi
  echo "Built $name: develop + CI overlay + ${#commits[@]} commit(s) from PR #$pr."
  echo "Review, then push: git push -u origin $name"
}

main "$@"
