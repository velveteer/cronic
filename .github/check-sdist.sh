#!/usr/bin/env bash
# Build and test the release tarball in a project of its own, so nothing the
# workspace's cabal.project provides can stand in for a file the sdist lacks.
set -euo pipefail

version=$(awk '/^version:/ { print $2; exit }' cronic.cabal)
tarball="$(pwd)/dist-newstyle/sdist/cronic-${version}.tar.gz"
test -f "$tarball" || { echo "Missing release tarball: $tarball" >&2; exit 1; }

project=$(mktemp -d)
trap 'rm -rf "$project"' EXIT

tar -xzf "$tarball" -C "$project"
printf 'packages: cronic-%s\n' "$version" > "$project/cabal.project"

(
  cd "$project"
  cabal build all --enable-tests "$@"
  cabal test all --test-show-details=direct "$@"
)
