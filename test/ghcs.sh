#!/usr/bin/env bash
#
# Runs bk's test suite under each GHC given, or under every GHC in
# $GHC_VERSIONS. Exits non-zero if any of them fail.
#
# Usage: ghcs.sh [VERSION...]

versions=("$@")
((${#versions[@]})) || read -ra versions <<<"$GHC_VERSIONS"

results=() failed=0
for v in "${versions[@]}"; do
  printf '\n== GHC %s\n' "$v"
  if cabal test -w "ghc-$v" -f debug --enable-tests --test-show-details=direct; then
    results+=("ok    ghc-$v")
  else
    results+=("FAIL  ghc-$v") failed=1
  fi
done

printf '\n'
printf '%s\n' "${results[@]}"
exit "$failed"
