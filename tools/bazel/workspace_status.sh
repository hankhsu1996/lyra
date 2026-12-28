#!/usr/bin/env bash
# What Bazel asks of the checkout before each build: the commit it is at, which
# `//:lyra` records. The key begins with `STABLE_` because Bazel builds again
# what reads one when its value changes, and not what reads any other key.
#
# A source tree that is no checkout answers nothing, and the search for one
# stops at the tree itself, so an archive unpacked inside another repository
# does not answer that repository's commit.
if commit=$(GIT_CEILING_DIRECTORIES=$(dirname "$PWD") git rev-parse --verify HEAD 2>/dev/null); then
  echo "STABLE_LYRA_COMMIT $commit"
fi
