#!/bin/sh
# Get the lists of package versions that a release was tested with on its
# branch, because main does not test the same files again. The run on main keeps
# them, so the runs of the branch can be deleted.
#   .github/scripts/versions_from_branch.sh <folder to put them in>
# Needs both parents of the commit (fetch-depth: 2 or 0), GITHUB_REPOSITORY and
# GH_TOKEN, with the permission actions: read.
set -eu
folder=$1
commit=$(git rev-parse HEAD)
# after a merge the branch was tested, which has the same files
branch=$(git rev-parse --verify --quiet 'HEAD^2' || echo "$commit")

# the newest run that made this list
run_with() {
  gh api "repos/$GITHUB_REPOSITORY/actions/artifacts?name=$1&per_page=100" \
    --jq "[.artifacts[] | select(.expired | not) |
      select(.workflow_run.head_sha == (\"$commit\", \"$branch\"))] |
      max_by(.created_at) | .workflow_run.id // empty"
}

mkdir -p "$folder"
run=$(run_with versions)
if [ -z "$run" ]; then
  echo "::error::No list of versions from the branch. Start R-CMD-check.yaml" \
    "by hand on main, and when it is green, this job again" >&2
  exit 1
fi
gh run download "$run" --repo "$GITHUB_REPOSITORY" --name versions --dir "$folder"

# only in a package with slow tests apart
run=$(run_with versions-slow)
if [ -n "$run" ]; then
  gh run download "$run" --repo "$GITHUB_REPOSITORY" --name versions-slow --dir "$folder"
fi
ls "$folder"
