#!/usr/bin/env bash
# build_inclxx_deex.sh -- configure, build, test and install INCLXXDeEx into ./install.
#
# Run it with the toolchain that built Geant4 (here: the GENIE pixi environment):
#   pixi run --manifest-path <genie-install>/build-genie-incl-pixi/pixi.toml bash build_inclxx_deex.sh
#
# Knobs (environment variables, all optional):
#   INCLXX_SOURCE_DIR   another INCL++ source tree to build from   default: the copy in ./de-excitation and ./data
#   GEANT4_PREFIX       Geant4 installation                 default ../geant4/install, else the geant4-config on PATH
#   INCLXX_DEEX_PREFIX  install prefix                      default ./install
#   INCLXX_DEEX_NJOBS   parallel jobs                       default `nproc`
set -euo pipefail
log() { printf '\n=== %s  [%s]\n' "$*" "$(date '+%F %T')"; }
die() { printf 'build_inclxx_deex.sh: ERROR: %s\n' "$*" >&2; exit 1; }

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
TOP="$(dirname "$HERE")"
SRC_ARG=()   # empty: CMake uses the copy of the INCL++ codes inside this package
if [[ -n "${INCLXX_SOURCE_DIR:-}" ]]; then SRC_ARG=(-DINCLXX_SOURCE_DIR="$INCLXX_SOURCE_DIR"); fi
INCLXX_SOURCE_DIR="${INCLXX_SOURCE_DIR:-$HERE}"
if [[ -z "${GEANT4_PREFIX:-}" ]]; then   # this folder's Geant4 if there is one, else the geant4-config on PATH
  if [[ -x "$TOP/geant4/install/bin/geant4-config" ]]; then GEANT4_PREFIX="$TOP/geant4/install"
  elif command -v geant4-config >/dev/null; then GEANT4_PREFIX="$(geant4-config --prefix)"
  else GEANT4_PREFIX="$TOP/geant4/install"; fi
fi
PREFIX="${INCLXX_DEEX_PREFIX:-$HERE/install}"
BLD="$HERE/build"
NJOBS="${INCLXX_DEEX_NJOBS:-$(nproc)}"
T0=$(date +%s)

log "preflight"
for tool in cmake g++ gfortran nm; do command -v "$tool" >/dev/null || die "$tool not found on PATH"; done
[[ -f "$INCLXX_SOURCE_DIR/de-excitation/include/G4INCLIDeExcitation.hh" ]] || die "no INCL++ de-excitation sources under $INCLXX_SOURCE_DIR (sync_from_inclxx.sh restores the copy in this package)"
[[ -x "$GEANT4_PREFIX/bin/geant4-config" ]] || die "no Geant4 at GEANT4_PREFIX=$GEANT4_PREFIX"
printf 'INCL++ codes   %s (%s)\nGeant4         %s (%s)\ninstall prefix %s\ncompilers      g++ %s, gfortran %s\njobs           %s\n' \
       "$INCLXX_SOURCE_DIR" "$(head -n 1 "$INCLXX_SOURCE_DIR/UPSTREAM_VERSION" 2>/dev/null || echo "INCL++ source tree")" "$GEANT4_PREFIX" "$("$GEANT4_PREFIX/bin/geant4-config" --version)" "$PREFIX" \
       "$(g++ -dumpfullversion)" "$(gfortran -dumpfullversion)" "$NJOBS"

log "configure"
rm -rf "$BLD"
cmake -S "$HERE" -B "$BLD" \
  ${SRC_ARG[@]+"${SRC_ARG[@]}"} \
  -DGeant4_DIR="$GEANT4_PREFIX/lib/cmake/Geant4" \
  ${CONDA_PREFIX:+-DCMAKE_PREFIX_PATH="$CONDA_PREFIX"} \
  -DCMAKE_INSTALL_PREFIX="$PREFIX"

log "build (-j$NJOBS)"
cmake --build "$BLD" -j"$NJOBS"

log "test"
ctest --test-dir "$BLD" --output-on-failure

log "install"
[[ "$PREFIX" == "$HERE/install" ]] && rm -rf "$PREFIX"   # only ever wipe the default in-tree prefix
cmake --install "$BLD" > "$BLD/install.log"
"$PREFIX/bin/inclxx-deex-config" --version --models --geant4-version | sed 's/^/installed: version, codes, Geant4: /'
"$PREFIX/bin/inclxx-deex-config" --inclxx-source | sed 's/^/installed: INCL++ codes from /'

log "INCLXX_DEEX_OK in $(( $(date +%s) - T0 )) s -- $PREFIX"
