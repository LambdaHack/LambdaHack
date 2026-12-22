#!/usr/bin/env bash
# Builds the wasm toolchain the deploy ships the reactor with (R5c, B.21 of
# docs/wasm-frontend-unified-plan.md): ghc-wasm-meta's stock wasm32-wasi GHC
# 9.12, rebuilt from its own source commit with WebAssembly's tail calls
# (-mtail-call among the C compiler flags, which GHC's wasm backend reads to
# emit return_call), into PREFIX, a toolchain as self-contained as
# ~/.ghc-wasm: ghc-wasm-meta's setup.sh, at the commit that installed the stock
# toolchain, installs wasi-sdk, node, binaryen, cabal and the stock GHC there,
# and the GHC built here replaces the stock one, installed as setup.sh installs
# it. The source, the boot tools and the logs go to WORK, which can be deleted
# afterwards.
#
# The GHC recipe is haskell-wasm/ghc's CI job
# x86_64-linux-alpine3_23-wasm-cross_wasm32-wasi-release+host_fully_static+text_simdutf
# at the pinned commit, which ghc-wasm-meta's 9.12 bindist mirrors: boot GHC
# 9.10.3, alex 3.2.7.4, happy 1.20.1.1, configure with ghc-wasm-meta's env.
# Deviations, none reaching the generated code (the same build without
# -mtail-call gives LambdaHack a reactor byte-identical to the stock
# toolchain's): the flavour's host_fully_static is no_dynamic_ghc, its static
# link failing against glibc; no docs and no testsuite; binary-dist-dir in place
# of the compressed bindist; the host's autoconf. Cabal builds with this GHC
# need --no-semaphore, failing without it on `semOpen: does not exist`.
#
# Takes long, the GHC build most of it, and needs the network: run it in the
# background, unsandboxed. A run that did not happen exits 2.
#
# Usage: tools/build-wasm-tailcall.sh [PREFIX [WORK]]
#   PREFIX, which setup.sh deletes first, defaults to ~/slop/ghc-wasm-tailcall;
#   WORK, outside PREFIX, to PREFIX.build; BOOT (default ghc-9.10.3) and CABAL
#   (default cabal) name the host tools.
set -euo pipefail
trap 'exit 2' ERR
PREFIX=$(realpath -m "${1:-$HOME/slop/ghc-wasm-tailcall}")
WORK=$(realpath -m "${2:-$PREFIX.build}")
case "$WORK/" in
  "$PREFIX/"*) echo "WORK $WORK is inside PREFIX $PREFIX"; exit 2 ;;
esac
BOOT=$(command -v "${BOOT:-ghc-9.10.3}") || { echo "no boot GHC"; exit 2; }
CABAL=$(command -v "${CABAL:-cabal}") || { echo "no cabal"; exit 2; }
GHC_REPO=https://gitlab.haskell.org/haskell-wasm/ghc.git
GHC_COMMIT=b5f13cfc22125aa6447baf0765e645862d097c31
META_REPO=https://gitlab.haskell.org/haskell-wasm/ghc-wasm-meta.git
META_COMMIT=19538cddcd
JOBS=$(nproc)
stamp() { echo "== $1 $(date +%T)"; }
mkdir -p "$WORK"

stamp "ghc-wasm-meta at $META_COMMIT into $PREFIX"
[ -d "$WORK/ghc-wasm-meta" ] || git clone -q "$META_REPO" "$WORK/ghc-wasm-meta"
git -C "$WORK/ghc-wasm-meta" checkout -q "$META_COMMIT"
(cd "$WORK/ghc-wasm-meta" && PREFIX=$PREFIX FLAVOUR=9.12 ./setup.sh) \
  > "$WORK/setup.log" 2>&1

stamp "GHC source at $GHC_COMMIT"
if [ ! -d "$WORK/ghc" ]; then
  git clone -q --no-checkout "$GHC_REPO" "$WORK/ghc"
  git -C "$WORK/ghc" fetch -q origin "$GHC_COMMIT"
fi
git -C "$WORK/ghc" checkout -q "$GHC_COMMIT"
git -C "$WORK/ghc" submodule update -q --init --recursive

stamp "alex and happy"
"$CABAL" install -w "$BOOT" --installdir="$WORK/tools/bin" \
  --overwrite-policy=always alex-3.2.7.4 happy-1.20.1.1 > "$WORK/tools.log" 2>&1

# ghc-wasm-meta's env without its GHC and cabal on PATH, as the CI job sources
# it (setup.sh with SKIP_GHC=1 there), and with -mtail-call in the C and C++
# flags of both stages; the env's ${VAR:-default} keeps what is exported here.
F="-Wno-error=int-conversion -O3 -mcpu=lime1 -mreference-types -msimd128 -mtail-call"
export CONF_CC_OPTS_STAGE2="$F" CONF_CC_OPTS_STAGE1="$F"
export CONF_CXX_OPTS_STAGE2="-fno-exceptions $F"
export CONF_CXX_OPTS_STAGE1="-fno-exceptions $F"
export CONFIGURE_ARGS="--host=x86_64-linux --target=wasm32-wasi --with-intree-gmp --with-system-libffi"
sed -e '/wasm32-wasi-ghc\/bin/d' -e '/wasm32-wasi-cabal\/bin/d' \
  "$PREFIX/env" > "$WORK/build.env"
# shellcheck disable=SC1091
. "$WORK/build.env"

cd "$WORK/ghc"
stamp "configure"
# CONFIGURE_ARGS is a word list, as in ghc-wasm-meta's own use of it.
# shellcheck disable=SC2086
{ python3 boot; # not && here, which would hide a failure from set -e
  ./configure --enable-tarballs-autodownload $CONFIGURE_ARGS \
    --target=wasm32-wasi --disable-numa HAPPY="$WORK/tools/bin/happy" \
    ALEX="$WORK/tools/bin/alex" GHC="$BOOT"; } > "$WORK/configure.log" 2>&1

stamp "hadrian, -j$JOBS"
GHC=$BOOT CABAL=$CABAL hadrian/build-cabal \
  --flavour=release+no_dynamic_ghc+text_simdutf -j"$JOBS" --broken-test= \
  --bignum=gmp --docs=none binary-dist-dir > "$WORK/hadrian.log" 2>&1

stamp "install into $PREFIX/wasm32-wasi-ghc"
B=$(ls -d "$WORK"/ghc/_build/bindist/ghc-*-wasm32-wasi)
rm -rf "$PREFIX/wasm32-wasi-ghc"
(cd "$B" && sh -c ". $PREFIX/env && ./configure \$CONFIGURE_ARGS --prefix=$PREFIX/wasm32-wasi-ghc && RelocatableBuild=YES exec make install -j") \
  > "$WORK/install.log" 2>&1
command grep -lrIF "$PREFIX" "$PREFIX/wasm32-wasi-ghc" |
  xargs sed -i "s@$PREFIX@\$topdir/../..@g"
"$PREFIX/wasm32-wasi-ghc/bin/wasm32-wasi-ghc-pkg" recache

command grep -q -- '-mtail-call' "$PREFIX/wasm32-wasi-ghc/lib/settings" ||
  { echo "the installed settings lack -mtail-call"; exit 1; }
stamp "done: . $PREFIX/env"
