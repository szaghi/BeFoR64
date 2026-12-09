#!/usr/bin/env bash
# Render the gallery of the landing pages: terminal captures of the gallery examples, as SVG images.
#
#   docs/examples/*.f90                                   the example programs (hand-written)
#   docs/public/gallery/<name>.svg and <name>-dark.svg    generated here, never edited by hand
#
# BeFoR64 draws no figures: the gallery shows what its examples print. The library is built by FoBiS (mode static-gnu,
# gfortran, on the CPU) in a scratch directory, every example is compiled against it as a user program would be
# (`gfortran -I<mods> prog.f90 libbase64.a`, with -fcheck=all) and run there with a minimal environment; the captures,
# "$ ./<name>" then the output, are rendered by scripts/ansi2svg.py in the documentation's colours (light and dark), in
# a terminal window of 64 columns and at least 7 lines. The examples print only values fixed by the program (the
# Base64 codes, the decoded values, sizes), so running this twice gives the same bytes.
#
# Usage: bash scripts/gallery.sh      (FC=/path/to/gfortran: another gfortran, the one fobis uses must match it)
set -euo pipefail
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
examples=$root/docs/examples
gallery=$root/docs/public/gallery
fc=${FC:-gfortran}
command -v "$fc" > /dev/null || { echo "gallery: Fortran compiler '$fc' not found (set FC)" >&2; exit 1; }
export CUDA_VISIBLE_DEVICES= # the gallery shows CPU runs
build=$(mktemp -d)
trap 'rm -rf -- "$build"' EXIT
mkdir -p "$build/bin" "$build/run" "$build/out"
cd "$root"
[ -d src/third_party/PENF ] || fobis fetch > "$build/fetch.log" 2>&1 || {
  cat "$build/fetch.log"; echo "gallery: fobis fetch failed" >&2; exit 1; }
fobis build --mode static-gnu --build-dir "$build/lib/" > "$build/lib.log" 2>&1 || {
  cat "$build/lib.log"; echo "gallery: library build failed" >&2; exit 1; }
for src in "$examples"/*.f90; do
  name=$(basename "$src" .f90)
  "$fc" -O2 -fcheck=all -I"$build/lib/mod" -J"$build/bin" -o "$build/bin/$name" "$src" "$build/lib/libbase64.a"
  {
    printf '$ ./%s\n' "$name"
    (cd "$build/run" && env -i PATH=/usr/bin:/bin LC_ALL=C LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}" \
                        GFORTRAN_ERROR_BACKTRACE=0 "$build/bin/$name" < /dev/null 2>&1)
  } > "$build/out/$name.txt"
done
mkdir -p "$gallery"
rm -f -- "$gallery"/*.svg
image() { # image NAME TITLE
  local name=$1 title=$2
  python3 "$root/scripts/ansi2svg.py" --theme light --cols 64 --rows 7 --title "$title" "$build/out/$name.txt" \
          "$gallery/$name.svg"
  python3 "$root/scripts/ansi2svg.py" --theme dark --cols 64 --rows 7 --title "$title" "$build/out/$name.txt" \
          "$gallery/$name-dark.svg"
}
image encode    'docs/examples/encode.f90'
image decode    'docs/examples/decode.f90'
image roundtrip 'docs/examples/roundtrip.f90'
echo "gallery: $(ls "$gallery"/*.svg | wc -l) images in docs/public/gallery"
