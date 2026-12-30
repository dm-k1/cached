#!/bin/sh
# Which commit must the changed files be compared with? Prints its number.
#   a branch try/...   where it left main. Not the previous push: a new branch
#                      has none, and after a rewrite it is another version of
#                      the same work
#   a pull request     the base branch: GitHub checks out a merge, and this is
#                      its first parent
#   main               main before the push (BEFORE)
# Needs the whole history (fetch-depth: 0), GITHUB_REF and BEFORE.
case "$GITHUB_REF" in
  refs/heads/try/*)
    git merge-base origin/main HEAD || {
      echo "::error::This branch and main have no commit in common" >&2
      exit 1
    }
    ;;
  refs/pull/*) git rev-parse --verify 'HEAD^1' ;;
  *) echo "$BEFORE" ;;
esac
