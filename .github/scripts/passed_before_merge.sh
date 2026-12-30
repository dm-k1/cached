#!/bin/sh
# Did the files of this commit on main already pass on a branch? Prints true
# only when
#   - this workflow passed on exactly this commit, on a branch try/..., or
#   - this is a merge commit with exactly the files of the merged branch, and
#     ci-ok passed on that branch.
# When unsure: false, so the checks run.
#   .github/scripts/passed_before_merge.sh <main before the push>
# Needs both parents of the commit (fetch-depth: 2 or 0), GITHUB_REPOSITORY,
# GITHUB_WORKFLOW and GH_TOKEN, with the permissions actions: read and checks:
# read.
no() {
  echo "$1" >&2
  echo false
  exit 0
}

# Every run ends in ci-ok, so a run that passed means that ci-ok passed. Runs of
# a pull request do not count: it can be compared with another branch than main
commit=$(git rev-parse HEAD)
tried=$(gh api "repos/$GITHUB_REPOSITORY/actions/runs?head_sha=$commit&event=push&per_page=100" \
  --jq "[.workflow_runs[] | select(.name == \"$GITHUB_WORKFLOW\") |
    select(.head_branch | startswith(\"try/\"))] | max_by(.run_number) | .conclusion") ||
  no "GitHub did not answer"
if [ "$tried" = success ]; then
  echo "This commit passed on its try/ branch" >&2
  echo true
  exit 0
fi

branch=$(git rev-parse --verify --quiet 'HEAD^2') || no "Not tested on a try/ branch, and not a merge"
[ "$(git rev-parse 'HEAD^1')" = "$1" ] || no "More was pushed than one merge"
git diff --quiet "$branch" HEAD || no "main has other files than the branch"
# 15368 is GitHub Actions
passed=$(gh api "repos/$GITHUB_REPOSITORY/commits/$branch/check-runs?check_name=ci-ok&app_id=15368" \
  --jq '.check_runs | length > 0 and all(.conclusion == "success")') || no "GitHub did not answer"
[ "$passed" = true ] || no "ci-ok did not pass on the branch"
echo "The same files passed on the branch: $branch" >&2
echo true
