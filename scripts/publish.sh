#!/bin/bash
# Publish the app as a release at GitHub, where update-seance gets it.
#
#   scripts/publish.sh    build what's on main at GitHub, notarize it and publish it
#
# The version is the one in seance.asd, and each can be published once. Raise it first.
#
# On your own Mac it builds in a temporary folder, so it doesn't matter what you're in the
# middle of here, and what isn't pushed to main isn't in it. It needs what build.sh needs,
# and gh, signed in. .github/workflows/app.yml runs it too, after building, and then the
# app that GitHub built takes the place of one from your Mac.
set -euo pipefail
cd "$(dirname "$0")/.."
export GH_REPO=linuxguydotdev/Seance

if [[ -z "${GITHUB_ACTIONS:-}" ]]; then
  gh auth status --hostname github.com >/dev/null || { echo "Sign in with gh auth login first" >&2; exit 1; }
  git fetch --quiet --tags origin main
  version=$(git show origin/main:seance.asd | sed -n 's/^ *:version "\(.*\)"$/\1/p')
  if gh release view "v$version" >/dev/null 2>&1; then
    echo "$version is already published. Raise :version in seance.asd on main first." >&2
    exit 1
  fi
  here=$PWD
  work=$(mktemp -d "${TMPDIR:-/tmp}/seance-publish.XXXXXX")
  trap 'cd "$here"; git worktree remove --force "$work/Seance" || true; rm -rf "$work"' EXIT
  git worktree add --quiet --detach "$work/Seance" origin/main
  library=vendor/cl-libghostty/libghostty-vt.1.dylib
  if [[ -f "$library" ]]; then cp "$library" "$work/Seance/$library"; fi # saves building it
  cd "$work/Seance"
  scripts/test.sh >"$work/tests.log" 2>&1 || { grep FAIL "$work/tests.log" >&2 || tail -20 "$work/tests.log" >&2; exit 1; }
  scripts/build.sh
fi

read -r version _ <build/latest.txt
tag=v$version
xcrun stapler validate -q build/Seance.app # only what Apple has notarized
cp "build/Seance-$version.zip" build/Seance.zip

if gh release view "$tag" >/dev/null 2>&1; then
  released=$(git rev-parse "$tag^{commit}")
  [[ "$released" == "$(git rev-parse HEAD)" ]] ||
    { echo "$tag was published from another commit, $released" >&2; exit 1; }
  gh release upload "$tag" build/Seance.zip --clobber
  echo "Replaced the app in $tag"
else
  before=$(git describe --tags --abbrev=0 --match 'v*' 2>/dev/null || true)
  git log -50 --no-merges --format='- %s' "${before:+$before..}HEAD" >build/changes.md
  gh release create "$tag" build/Seance.zip build/latest.txt --latest \
     --target "$(git rev-parse HEAD)" --title "Seance $version" \
     --notes-file build/changes.md
fi
