#!/bin/sh
# Did the files of this commit on main already pass on the branch? Prints true
# only for a merge commit that has exactly the files of the merged branch, when
# that branch's ci-ok passed. When unsure: false, so the checks run.
#   .github/scripts/passed_before_merge.sh <main before the push>
# Needs both parents of the commit (fetch-depth: 2), GITHUB_REPOSITORY and
# GH_TOKEN.
no() {
  echo "$1" >&2
  echo false
  exit 0
}

branch=$(git rev-parse --verify --quiet 'HEAD^2') || no "Not a merge"
[ "$(git rev-parse 'HEAD^1')" = "$1" ] || no "More was pushed than one merge"
git diff --quiet "$branch" HEAD || no "main has other files than the branch"
# 15368 is GitHub Actions
passed=$(gh api "repos/$GITHUB_REPOSITORY/commits/$branch/check-runs?check_name=ci-ok&app_id=15368" \
  --jq '.check_runs | length > 0 and all(.conclusion == "success")') || no "GitHub did not answer"
[ "$passed" = true ] || no "ci-ok did not pass on the branch"
echo "The same files passed on the branch: $branch" >&2
echo true
