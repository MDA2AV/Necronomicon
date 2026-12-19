#!/bin/sh
# Builds tests/json/build/njtool against src/nec-json.cob. Run from the repo root,
# where cobc is (the necro-dev image, or a GnuCOBOL 3.2 install).
set -e
mkdir -p tests/json/build
FLAGS="-free -O2 -fstatic-call -I copy -A -Wno-builtin-declaration-mismatch -A -fno-tree-slp-vectorize"
cobc -c $FLAGS -o tests/json/build/nec-json.o src/nec-json.cob
cobc -x $FLAGS -o tests/json/build/njtool tests/json/njtool.cob tests/json/build/nec-json.o
