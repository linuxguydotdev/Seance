#!/bin/sh
# Build Seance for the Linux that this runs on.
#
#   scripts/build-linux.sh             make build/seance and a .tar.gz of it
#   scripts/build-linux.sh --install   ...then install it for you, in ~/.local
#
# build/seance is a folder with everything but SDL3 and SDL3_ttf, which have to be
# installed on the computer that runs it. Start build/seance/seance.
set -eu
cd "$(dirname "$0")/.."

install=0
case "${1:-}" in
  "") ;;
  --install) install=1 ;;
  -h|--help) sed -n '2,9p' "$0"; exit 0 ;;
  *) echo "unknown option: $1 (see --help)" >&2; exit 2 ;;
esac
[ "$(uname -s)" = Linux ] || { echo "This is for Linux. On a Mac, use scripts/build.sh." >&2; exit 1; }

version=$(sed -n 's/^ *:version "\(.*\)"$/\1/p' seance.asd)
folder=build/seance
rm -rf "$folder"
mkdir -p "$folder"

# The extra modules are ones Sly asks for, which SBCL can't find from here later.
# Without --no-userinit and --no-sysinit, this computer's ~/.sbclrc would become part of the
# app, for everyone who runs it. The app loads the one of whoever runs it when it starts.
sbcl --noinform --non-interactive --no-userinit --no-sysinit --load load.lisp \
  --eval '(mapc (function require) (list :sb-cltl2 :sb-introspect :sb-posix :sb-bsd-sockets :sb-sprof))' \
  --eval "(seance::save-app \"$folder/seance\")" >build/lisp.log 2>&1 ||
  { tail -40 build/lisp.log >&2; echo "Lisp couldn't save the app" >&2; exit 1; }
cp -L "${LIBGHOSTTY_VT:-vendor/cl-libghostty/libghostty-vt.so.1}" "$folder/libghostty-vt.so.1"
cp init.lisp "$folder/"
cp assets/icon.svg "$folder/seance.svg"
cp -R src "$folder/src"
archive=build/seance-$version-linux-$(uname -m).tar.gz
tar -czf "$archive" -C build seance
echo "$folder ($(du -sh "$folder" | cut -f1)), $archive"

if [ "$install" = 1 ]; then
  place=$HOME/.local/lib/seance
  mkdir -p "$HOME/.local/lib" "$HOME/.local/bin" "$HOME/.local/share/applications" \
           "$HOME/.local/share/icons/hicolor/scalable/apps"
  # One that's running keeps the files it has open.
  rm -rf "$place.new"
  cp -R "$folder" "$place.new"
  rm -rf "$place"
  mv "$place.new" "$place"
  ln -sf "$place/seance" "$HOME/.local/bin/seance"
  cp assets/icon.svg "$HOME/.local/share/icons/hicolor/scalable/apps/seance.svg"
  cat >"$HOME/.local/share/applications/seance.desktop" <<DESKTOP
[Desktop Entry]
Type=Application
Name=Seance
Comment=A terminal emulator you extend from the inside
Exec="$place/seance"
Icon=seance
StartupWMClass=seance
Categories=System;TerminalEmulator;
DESKTOP
  echo "Installed in $place. Start it from the desktop, or as ~/.local/bin/seance."
fi
