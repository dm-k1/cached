#!/bin/sh
# Is this commit going to be a release? Prints true when the version in
# DESCRIPTION is one of a release, such as 0.5.1 and not 0.5.1.9000, and has no
# tag yet (v0.5.1). Then every check of a release runs, before it is on main.
# Needs the tags (fetch-depth: 0).
version=$(sed -n 's/^Version:[[:space:]]*//p' DESCRIPTION)
if ! echo "$version" | grep -qE '^[0-9]+\.[0-9]+\.[0-9]+$'; then
  echo "Version $version is not one of a release" >&2
  echo false
elif git rev-parse --verify --quiet "refs/tags/v$version" > /dev/null; then
  echo "$version is released already" >&2
  echo false
else
  echo "$version is a new release" >&2
  echo true
fi
