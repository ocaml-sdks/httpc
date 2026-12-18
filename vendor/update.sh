#!/bin/sh
# Copies httpun and h2 into vendor/, from the commits of the forks named in
# vendor/HTTPUN_VERSION and vendor/OCAML_H2_VERSION:
#   vendor/update.sh HTTPUN_CLONE OCAML_H2_CLONE
# Each clone is a clone of the fork that has the commit; its working tree is
# neither used nor changed. Or, to try a working tree of h2 (as
# bench/run_h2.sh does; `git checkout vendor` undoes it):
#   vendor/update.sh --h2-tree OCAML_H2_CHECKOUT
#
# Only the libraries' sources and the licences are copied, and renamed so
# that a program can link httpc together with the released httpun and h2:
# - the libraries are navette_httpun_types, navette_httpun, navette_hpack
#   and navette_h2, of the navette-wire package (vendor/*/dune, which this
#   script leaves alone);
# - the main modules Httpun, Hpack and H2 become Navette_httpun,
#   Navette_hpack and Navette_h2, and the references to Httpun_types and
#   Hpack change accordingly.
# The copies are not edited by hand: a change goes to the fork, then its
# commit to the *_VERSION file, then this script runs again.
set -e
vendor=$(cd "$(dirname "$0")" && pwd)
tmp=$(mktemp -d "${TMPDIR:-/tmp}/httpc-vendor.XXXXXX")
trap 'rm -rf "$tmp"' EXIT

# copy SRC DST: the .ml and .mli files of the directory SRC, and no others.
copy() {
  mkdir -p "$2"
  rm -f "$2"/*.ml "$2"/*.mli
  for f in "$1"/*.ml "$1"/*.mli; do
    [ -e "$f" ] && cp "$f" "$2/"
  done
  return 0
}

# rename DIR FROM TO: the main module FROM of DIR becomes TO.
rename() {
  mv "$1/$2.ml" "$1/$3.ml"
  mv "$1/$2.mli" "$1/$3.mli"
}

# references FILES: to the renamed libraries (POSIX-portable: no sed -i or \b).
references() {
  for f in "$@"; do
    sed -E \
      -e 's/(^|[^A-Za-z0-9_])Httpun_types([^A-Za-z0-9_]|$)/\1Navette_httpun_types\2/g' \
      -e 's/(^|[^A-Za-z0-9_])Httpun_types([^A-Za-z0-9_]|$)/\1Navette_httpun_types\2/g' \
      -e 's/(^|[^A-Za-z0-9_])Hpack([^A-Za-z0-9_]|$)/\1Navette_hpack\2/g' \
      -e 's/(^|[^A-Za-z0-9_])Hpack([^A-Za-z0-9_]|$)/\1Navette_hpack\2/g' \
      "$f" > "$tmp/ref"
    mv "$tmp/ref" "$f"
  done
}

h2_from() {
  copy "$1/hpack/src" "$vendor/ocaml-h2/hpack"
  copy "$1/lib" "$vendor/ocaml-h2/lib"
  cp "$1/LICENSE" "$vendor/ocaml-h2/LICENSE"
  cp "$1/httpaf.LICENSE" "$vendor/ocaml-h2/httpaf.LICENSE"
  rename "$vendor/ocaml-h2/hpack" hpack navette_hpack
  rename "$vendor/ocaml-h2/lib" h2 navette_h2
  references "$vendor"/ocaml-h2/lib/*.ml*
}

if [ "$1" = --h2-tree ]; then
  if [ "$#" -ne 2 ]; then
    echo "usage: $0 --h2-tree OCAML_H2_CHECKOUT" >&2
    exit 2
  fi
  h2_dir=$(cd "$2" && pwd)
  h2_from "$h2_dir"
  exit 0
fi

if [ "$#" -ne 2 ]; then
  echo "usage: $0 HTTPUN_CLONE OCAML_H2_CLONE" >&2
  exit 2
fi

mkdir "$tmp/httpun" "$tmp/h2"
git -C "$1" archive "$(cat "$vendor/HTTPUN_VERSION")" LICENSE types lib |
  tar -x -C "$tmp/httpun"
git -C "$2" archive "$(cat "$vendor/OCAML_H2_VERSION")" \
  LICENSE httpaf.LICENSE hpack/src lib | tar -x -C "$tmp/h2"

copy "$tmp/httpun/types" "$vendor/httpun/types"
copy "$tmp/httpun/lib" "$vendor/httpun/lib"
cp "$tmp/httpun/LICENSE" "$vendor/httpun/LICENSE"
rename "$vendor/httpun/lib" httpun navette_httpun
references "$vendor"/httpun/lib/*.ml*
h2_from "$tmp/h2"
