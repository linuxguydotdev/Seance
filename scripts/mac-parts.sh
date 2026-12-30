#!/bin/bash
# Get the parts of Seance.app that come from elsewhere, made for old versions of macOS:
# SBCL, SDL3, SDL3_ttf and libghostty-vt. Homebrew's need the macOS of the Mac they were
# installed on, and libghostty-vt normally needs macOS 13.
#
#   scripts/mac-parts.sh 11.0    get the ones for macOS 11.0 and later, print their folder
#
# build.sh runs it. The folder has bin/sbcl, lib/sbcl/, libSDL3.0.dylib, libSDL3_ttf.0.dylib
# and libghostty-vt.1.dylib. SBCL is compiled from source, by the SBCL that's installed, and
# so is libghostty-vt, which takes a few minutes. The others are SDL's own downloads. All of
# it is kept in ~/Library/Caches/Seance, so that's only once for each set of versions.
#
# To take a newer version, change it here together with its checksum. Don't use anything of
# SDL3 in Seance that's newer than the versions here.
set -euo pipefail

SBCL=2.7.0
SBCL_SHA=e53a19dae911fd4071368b68701766cda4891c013fcbc1cc6ae0e72bc75a0d88
SDL=3.4.22
SDL_SHA=9f5e89a9280b25ed82fc74f647d56fc75e5aac10da3e79851db43c9725365231
TTF=3.2.2
TTF_SHA=2c7035eba9e63df137dbe95d2672f4c52e68d76bf6dd7c47a325f29bb6ba3cf7

[[ $# -eq 1 ]] || { sed -n '2,15p' "$0" >&2; exit 2; }
export MACOSX_DEPLOYMENT_TARGET=$1 # the C compiler reads this
ghostty=$(cd "$(dirname "$0")/.." && pwd)/vendor/cl-libghostty/libghostty.sh
VT=$(sed -n 's/^version=//p' "$ghostty")
parts=$HOME/Library/Caches/Seance/macos-$1-sbcl-$SBCL-sdl-$SDL-ttf-$TTF-vt-$VT
if [[ -d "$parts" ]]; then echo "$parts"; exit 0; fi

mkdir -p "$(dirname "$parts")"
work=$(mktemp -d "${TMPDIR:-/tmp}/seance-parts.XXXXXX")
new=$(mktemp -d "$parts.XXXXXX") # it gets its real name when everything is in it
trap 'hdiutil detach -quiet "$work/disk" 2>/dev/null || true; rm -rf "$work" "$new"' EXIT

fetch() { # address, checksum, file
  curl -fsSL --retry 3 -o "$3" "$1"
  echo "$2  $3" | shasum -a 256 -c - >/dev/null || { echo "$1 has another checksum" >&2; exit 1; }
}

echo "Getting SDL3 $SDL and SDL3_ttf $TTF" >&2
take_library() { # disk image, library
  mkdir -p "$work/disk"
  hdiutil attach -quiet -nobrowse -readonly -mountpoint "$work/disk" "$1"
  lipo "$work/disk/$2.xcframework/macos-arm64_x86_64/$2.framework/Versions/A/$2" \
       -thin arm64 -output "$new/lib$2.0.dylib"
  hdiutil detach -quiet "$work/disk"
  chmod u+w "$new/lib$2.0.dylib"
  install_name_tool -id "@rpath/lib$2.0.dylib" "$new/lib$2.0.dylib"
}
releases=https://github.com/libsdl-org
fetch "$releases/SDL/releases/download/release-$SDL/SDL3-$SDL.dmg" "$SDL_SHA" "$work/sdl.dmg"
fetch "$releases/SDL_ttf/releases/download/release-$TTF/SDL3_ttf-$TTF.dmg" "$TTF_SHA" "$work/ttf.dmg"
take_library "$work/sdl.dmg" SDL3
take_library "$work/ttf.dmg" SDL3_ttf
# They're frameworks, and look for each other as such. In the app they're next to each other.
install_name_tool -change @rpath/SDL3.framework/Versions/A/SDL3 @loader_path/libSDL3.0.dylib \
                  "$new/libSDL3_ttf.0.dylib"

echo "Compiling libghostty-vt $VT for macOS $1 (once, about a minute)" >&2
# Its build ignores the macOS version it's asked for and uses the one in Config.zig, so a
# copy of the script changes that first. The library appears next to the copy.
mkdir "$work/vt"
sed "s|^    cd \"\$source_dir\"\$|&; sed -i '' 's/\.major = 13,\$/.major = ${1%%.*},/' src/build/Config.zig|" \
    "$ghostty" >"$work/vt/libghostty.sh"
LIBGHOSTTY_WORK=$work/vt/source sh "$work/vt/libghostty.sh" >"$work/vt.log" 2>&1 ||
  { tail -40 "$work/vt.log" >&2; echo "libghostty-vt didn't compile" >&2; exit 1; }
mv "$work/vt/libghostty-vt.1.dylib" "$new/"

echo "Compiling SBCL $SBCL for macOS $1 (once, a few minutes)" >&2
fetch "https://downloads.sourceforge.net/project/sbcl/sbcl/$SBCL/sbcl-$SBCL-source.tar.bz2" \
      "$SBCL_SHA" "$work/sbcl.tar.bz2"
tar -xf "$work/sbcl.tar.bz2" -C "$work"
# Without core compression, which would need Homebrew's zstd.
(
  cd "$work/sbcl-$SBCL"
  unset SBCL_HOME
  sh make.sh --prefix="$new" --without-sb-core-compression &&
    INSTALL_ROOT=$new sh install.sh
) >"$work/sbcl.log" 2>&1 || { tail -40 "$work/sbcl.log" >&2; echo "SBCL didn't compile" >&2; exit 1; }

mv "$new" "$parts"
echo "$parts"
