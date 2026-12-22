#!/bin/sh
set -eu
cd -- "$(dirname -- "$0")"
exec opam exec --switch=. -- dune exec ./bin/main.exe -- "$@"
