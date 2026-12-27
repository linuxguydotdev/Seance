#!/bin/sh
# Check everything that doesn't need a window. Takes a few seconds.
cd "$(dirname "$0")/.." || exit
exec sbcl --noinform --disable-debugger --load load.lisp --load tests/tests.lisp </dev/null
