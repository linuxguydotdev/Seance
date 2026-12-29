#!/bin/bash
# Install what building Seance needs on a Mac at GitHub: SBCL, SDL3 and Quicklisp.
# .github/workflows/app.yml runs it. On your own Mac, README.md says what to install.
set -euo pipefail

export HOMEBREW_NO_INSTALL_CLEANUP=1
brew update --quiet
brew install --quiet sbcl sdl3 sdl3_ttf

work=$(mktemp -d)
cd "$work"
curl -fsSLO --retry 3 https://beta.quicklisp.org/quicklisp.lisp
echo "4a7a5c2aebe0716417047854267397e24a44d0cce096127411e9ce9ccfeb2c17  quicklisp.lisp" |
  shasum -a 256 -c -
sbcl --noinform --non-interactive --no-userinit --no-sysinit --load quicklisp.lisp \
     --eval '(quicklisp-quickstart:install)' >quicklisp.log || { tail -40 quicklisp.log; exit 1; }
