#!/bin/sh
# We assume that dk2lisp is in the PATH
# Check the file given as first argument

set -euf
dk2lisp --preamble < "$1" | sbcl --noinform --noprint --disable-debugger
