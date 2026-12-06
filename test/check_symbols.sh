#!/bin/sh
# Collision guard: no strongly defined symbol exported by libINCLXXDeEx may also be defined by
# a Geant4 library. (Geant4 carries its own ABLA under the same class names; if one of those
# names leaked out of this library, the two copies could call into each other.)
#
# Weak symbols are not checked: those are inline functions and templates compiled from the very
# same Geant4 headers on both sides, i.e. identical code that the loader is meant to merge.
#
#   usage: check_symbols.sh <path to libINCLXXDeEx.so> <Geant4 library directory>
set -eu
lib=$1
g4dir=$2
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

nm -D --defined-only "$lib" | awk 'NF==3 && $2 ~ /^[TDBRGS]$/ {print $3}' | sort -u > "$tmp/mine"
: > "$tmp/g4.raw"
for l in "$g4dir"/libG4*.so; do
  nm -D --defined-only "$l" | awk 'NF==3 {print $3}' >> "$tmp/g4.raw"
done
sort -u "$tmp/g4.raw" > "$tmp/g4"

# symbols every shared object defines
comm -12 "$tmp/mine" "$tmp/g4" | grep -vE '^(_init|_fini|_edata|_end|__bss_start|__bss_start__|__bss_end__|_bss_end__|__end__)$' > "$tmp/clash" || true

n=$(wc -l < "$tmp/clash")
if [ "$n" -ne 0 ]; then
  echo "FAILED: $n strongly defined symbols of $(basename "$lib") are also defined by Geant4 libraries in $g4dir:"
  if command -v c++filt >/dev/null 2>&1; then c++filt < "$tmp/clash" | head -40; else head -40 "$tmp/clash"; fi
  exit 1
fi
echo "ok: none of the $(wc -l < "$tmp/mine") strongly defined symbols of $(basename "$lib") is defined by a Geant4 library ($(wc -l < "$tmp/g4") Geant4 symbols checked)"
