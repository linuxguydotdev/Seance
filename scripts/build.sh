#!/bin/bash
# Build Seance.app, sign it and have Apple notarize it.
#
#   scripts/build.sh                 build, sign, notarize, staple, check, zip
#   scripts/build.sh --no-notarize   skip Apple (quick, for trying it on this Mac)
#   scripts/build.sh --install       ...then copy it to /Applications
#
# The results are build/Seance.app and build/Seance-VERSION.zip. The version is
# the one in seance.asd, and the build number is the time of the last commit, which
# is how UPDATE-SEANCE knows what's newer. build/latest.txt has both.
# The app holds SBCL and every library it needs.
#
# Env: SEANCE_SIGN_IDENTITY   signing identity (SHA-1 or name); default: your only
#                             "Developer ID Application" identity
#                             "-" signs without one, for this Mac only
#      SEANCE_NOTARY_PROFILE  notarytool keychain profile; needed unless --no-notarize,
#                             or instead of it, an App Store Connect API key:
#      SEANCE_NOTARY_KEY, SEANCE_NOTARY_KEY_ID, SEANCE_NOTARY_ISSUER_ID
#                             the .p8 file, and the two IDs that go with it
# Safe to run again. Credentials stay in the keychain.
set -euo pipefail
cd "$(dirname "$0")/.."

NAME=Seance
BUNDLE_ID=com.iknowbashfu.Seance
if [[ -n "${SEANCE_NOTARY_KEY:-}" ]]; then
  NOTARY_LOGIN=(--key "$SEANCE_NOTARY_KEY" --key-id "${SEANCE_NOTARY_KEY_ID:-}"
                --issuer "${SEANCE_NOTARY_ISSUER_ID:-}")
else
  NOTARY_LOGIN=(--keychain-profile "${SEANCE_NOTARY_PROFILE:-}")
fi
VERSION=$(sed -n 's/^ *:version "\(.*\)"$/\1/p' seance.asd)
BUILD=$(TZ=UTC git log -1 --date=format-local:%Y%m%d.%H%M%S --format=%cd)

NOTARIZE=1 INSTALL=0
for a in "$@"; do
  case "$a" in
    --no-notarize) NOTARIZE=0 ;;
    --install) INSTALL=1 ;;
    -h|--help) sed -n '2,20p' "$0"; exit 0 ;;
    *) echo "unknown option: $a (see --help)" >&2; exit 2 ;;
  esac
done

APP=build/$NAME.app
C=$APP/Contents
ZIP=build/$NAME-$VERSION.zip
WORK=$(mktemp -d "${TMPDIR:-/tmp}/seance-build.XXXXXX")
trap 'rm -rf "$WORK"' EXIT

step() { printf '\n==> %s\n' "$*"; }
die() { printf '\nerror: %s\n' "$*" >&2; exit 1; }

[[ -n "$VERSION" ]] || die "no :version in seance.asd"
[[ $NOTARIZE -eq 0 || -n "${NOTARY_LOGIN[1]}" ]] ||
  die "set SEANCE_NOTARY_PROFILE to your notarytool keychain profile, or use --no-notarize"
if [[ -n "${SEANCE_SIGN_IDENTITY:-}" ]]; then
  IDENTITY=$SEANCE_SIGN_IDENTITY
else
  ids=$(security find-identity -v -p codesigning | grep '"Developer ID Application:' || true)
  [[ $(printf '%s' "$ids" | grep -c .) -eq 1 ]] ||
    die "need exactly one 'Developer ID Application' identity; pick one with SEANCE_SIGN_IDENTITY=<SHA-1>. Found:
${ids:-none}"
  IDENTITY=$(printf '%s' "$ids" | awk '{print $2}')
fi

# --- build --------------------------------------------------------------------
step "Building $NAME $VERSION build $BUILD"
rm -rf "$APP" "$ZIP" build/latest.txt
mkdir -p "$C/MacOS" "$C/Frameworks" "$C/Resources/src" "$C/lib/sbcl"

SBCL=$(sbcl --noinform --non-interactive --no-userinit --no-sysinit \
            --eval '(write-string (namestring (truename sb-ext:*runtime-pathname*)))')
file -b "$SBCL" | grep -q Mach-O || die "$SBCL isn't SBCL's runtime"

# The program is SBCL's runtime under our name, plus a core file: all of Seance,
# compiled. The runtime looks for the core in ../lib/sbcl. (A core glued to the
# runtime would be one file, but codesign can't sign that.)
# The extra modules are ones Sly asks for, which the app has no SBCL_HOME to load from.
# Without --no-userinit and --no-sysinit, this computer's ~/.sbclrc would become part of the
# app, for everyone who runs it. The app loads the one of whoever runs it when it starts.
sbcl --noinform --non-interactive --no-userinit --no-sysinit --load load.lisp \
  --eval '(mapc (function require) (list :sb-cltl2 :sb-introspect :sb-posix :sb-bsd-sockets :sb-sprof))' \
  --eval "(setf seance::*build* \"$BUILD\")" \
  --eval "(seance::save-app \"$C/lib/sbcl/sbcl.core\")" >"$WORK/lisp.log" 2>&1 ||
  { tail -40 "$WORK/lisp.log" >&2; die "Lisp couldn't save the app"; }
cp "$SBCL" "$C/MacOS/$NAME"
cp -L "$(brew --prefix sdl3)/lib/libSDL3.0.dylib" "$(brew --prefix sdl3_ttf)/lib/libSDL3_ttf.0.dylib" \
      vendor/cl-libghostty/libghostty-vt.1.dylib "$C/Frameworks/"
cp src/*.lisp "$C/Resources/src/"
cp init.lisp "$C/Resources/"
chmod -R u+w "$APP"
# Editing these would break the signature, and the next build replaces them.
chmod a-w "$C/Resources/src/"*.lisp
chmod 755 "$C/MacOS/$NAME"

# Bring along whatever those load from Homebrew, and point them at the copies. Some name
# a neighbor as @rpath/..., which is also what a library calls itself, so leave that out.
homebrew_deps() {
  otool -L "$1" | awk 'NR > 1 {print $1}' | grep -E '^(/opt/homebrew|/usr/local|@rpath)/' |
    grep -vxF -e "$(otool -D "$1" | tail -n +2)" || true
}
bundle_deps() {
  local lib base from
  for lib in $(homebrew_deps "$1"); do
    base=$(basename "$lib")
    if [[ ! -f "$C/Frameworks/$base" ]]; then
      from=$lib
      if [[ $lib == @rpath/* ]]; then from=$(brew --prefix)/lib/$base; fi
      [[ -f "$from" ]] || die "$1 needs $lib, and $from isn't there"
      cp -L "$from" "$C/Frameworks/$base"
      chmod u+w "$C/Frameworks/$base"
      install_name_tool -id "@rpath/$base" "$C/Frameworks/$base" 2>/dev/null
      bundle_deps "$C/Frameworks/$base"
    fi
    install_name_tool -change "$lib" "@executable_path/../Frameworks/$base" "$1" 2>/dev/null
  done
}
for base in libSDL3.0.dylib libSDL3_ttf.0.dylib; do
  install_name_tool -id "@rpath/$base" "$C/Frameworks/$base" 2>/dev/null
done
for f in "$C/MacOS/$NAME" "$C/Frameworks/"*.dylib; do bundle_deps "$f"; done
for f in "$C/MacOS/$NAME" "$C/Frameworks/"*.dylib; do
  [[ -z "$(homebrew_deps "$f")" ]] || die "$f still needs $(homebrew_deps "$f")"
done

# The app needs the newest macOS that any of its parts was built for.
MACOS=$(for f in "$C/MacOS/$NAME" "$C/Frameworks/"*.dylib; do
          otool -l "$f" | awk '/LC_BUILD_VERSION/ {b=1} b && /minos/ {print $2; exit}'
        done | sort -V | tail -1)

ICONS=$WORK/icon.iconset
mkdir "$ICONS"
sips -s format png assets/icon.svg --out "$WORK/icon.png" >/dev/null
sips -s format png assets/icon-small.svg --out "$WORK/icon-small.png" >/dev/null
make_icon() { # pixels, name. Fine lines vanish at 32 pixels and below, so those use the bolder drawing.
  local from=$WORK/icon.png
  if [[ $1 -le 32 ]]; then from=$WORK/icon-small.png; fi
  sips -z "$1" "$1" "$from" --out "$ICONS/$2.png" >/dev/null
}
for size in 16 32 128 256 512; do
  make_icon $size "icon_${size}x${size}"
  make_icon $((size*2)) "icon_${size}x${size}@2x"
done
iconutil -c icns "$ICONS" -o "$C/Resources/icon.icns"

# The usage strings are what macOS shows when a program *in* the terminal asks.
usage() { printf '  <key>NS%sUsageDescription</key><string>A program running in %s wants to use %s.</string>\n' "$1" "$NAME" "$2"; }
cat >"$C/Info.plist" <<PLIST
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>CFBundleName</key><string>$NAME</string>
  <key>CFBundleDisplayName</key><string>$NAME</string>
  <key>CFBundleIdentifier</key><string>$BUNDLE_ID</string>
  <key>CFBundleExecutable</key><string>$NAME</string>
  <key>CFBundleIconFile</key><string>icon</string>
  <key>CFBundlePackageType</key><string>APPL</string>
  <key>CFBundleShortVersionString</key><string>$VERSION</string>
  <key>CFBundleVersion</key><string>$BUILD</string>
  <key>LSMinimumSystemVersion</key><string>$MACOS</string>
  <key>LSApplicationCategoryType</key><string>public.app-category.developer-tools</string>
  <key>NSHighResolutionCapable</key><true/>
$(usage AppleEvents "another app"; usage Camera "the camera"; usage Microphone "the microphone"
  usage Contacts "your contacts"; usage CalendarsFullAccess "your calendar"
  usage RemindersFullAccess "your reminders"; usage PhotoLibrary "your photos"
  usage LocationWhenInUse "your location"; usage BluetoothAlways "Bluetooth"
  usage LocalNetwork "your local network")
</dict>
</plist>
PLIST
plutil -lint -s "$C/Info.plist"

# --- sign, from the inside out ------------------------------------------------
step "Signing"
for f in "$C/Frameworks/"*.dylib; do
  codesign --force --timestamp --options runtime --sign "$IDENTITY" "$f"
done
codesign --force --timestamp --options runtime --entitlements scripts/entitlements.plist \
         --sign "$IDENTITY" "$APP"
codesign --verify --deep --strict "$APP"
codesign -dv --verbose=2 "$APP" 2>&1 | grep -E '^(Identifier|Authority=Developer|TeamIdentifier)' | sed 's/^/  /'

# --- notarize -----------------------------------------------------------------
if [[ $NOTARIZE -eq 1 ]]; then
  step "Notarizing (usually a few minutes)"
  ditto -c -k --keepParent "$APP" "$WORK/$NAME.zip"
  xcrun notarytool submit "$WORK/$NAME.zip" "${NOTARY_LOGIN[@]}" --wait \
        --output-format json >"$WORK/notary.json" || true
  ID=$(plutil -extract id raw -o - "$WORK/notary.json" 2>/dev/null || true)
  STATUS=$(plutil -extract status raw -o - "$WORK/notary.json" 2>/dev/null || true)
  if [[ "$STATUS" != Accepted ]]; then
    [[ -z "$ID" ]] || xcrun notarytool log "$ID" "${NOTARY_LOGIN[@]}" >&2 || true
    die "notarization: ${STATUS:-no answer} (submission ${ID:-none})"
  fi
  echo "  accepted, submission $ID"
  xcrun stapler staple -q "$APP"
  xcrun stapler validate -q "$APP"
  spctl -a -vv -t exec "$APP" 2>&1 | sed 's/^/  /'
fi

ditto -c -k --keepParent "$APP" "$ZIP"
echo "$VERSION $BUILD" >build/latest.txt
echo "  $APP ($(du -sh "$APP" | cut -f1 | tr -d ' ')), $ZIP ($(du -h "$ZIP" | cut -f1 | tr -d ' ')), macOS $MACOS or later"
[[ $NOTARIZE -eq 1 ]] || echo "  Not notarized: other Macs will refuse to open it."

# --- install ------------------------------------------------------------------
if [[ $INSTALL -eq 1 ]]; then
  step "Installing"
  DEST=/Applications/$NAME.app
  # Quitting it for you would kill whatever runs in its shell.
  ! pgrep -qf "^$DEST/Contents/MacOS/$NAME" || die "$NAME is running. Quit it, then run this again."
  rm -rf "$DEST.new"
  ditto "$APP" "$DEST.new"
  rm -rf "$DEST"
  mv "$DEST.new" "$DEST"
  echo "  $DEST"
fi
