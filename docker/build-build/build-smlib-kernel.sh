#!/bin/sh
# build-smlib-kernel.sh SMLIB_DIR [PREFIX] -- build the geometry kernel
# library of Gendl's smlib system into PREFIX (default /opt/smlib), for
# the Gendl images.  SMLIB_DIR is this checkout's smlib/ directory.
#
# The kernel is SMLib 10 as NVIDIA published it in usd-brep
# (https://github.com/NVIDIA-Omniverse/usd-brep, Apache License 2.0).
# Its source is not kept in Gendl: the image's build stage fetches one
# pinned commit, checks the archive against a recorded checksum, and
# compiles the kernel with the wrappers of SMLIB_DIR/kernel into one
# shared library (SMLIB_DIR/kernel/Makefile says how and why).  The
# runtime image takes PREFIX/runtime: the library, Gendl's NOTICE for
# it, the kernel's license and the release it was built from.  Only
# SMLIB_DIR/kernel and SMLIB_DIR/NOTICE are read, so an image build can
# run this before the rest of the checkout is copied in and repeat it
# only when the kernel side changes; docker/Dockerfile then holds the
# library to the names the Lisp side binds (kernel/check-exports).
#
# Needs a C++17 compiler, make, binutils, curl and sha256sum.  The
# same script serves x86-64 and arm64: the Makefile turns floating-point
# contraction off on arm64, as usd-brep's own build does, so that the
# two give the same results.
#
# To move to another release: change TAG, COMMIT and SHA256 (sha256sum
# of the commit's source archive), name the release in SMLIB_ORIGIN of
# SMLIB_DIR/kernel/Makefile and in SMLIB_DIR/NOTICE, regenerate
# nlib-compat.cpp (`make nlib-compat`, in SMLIB_DIR/kernel), and run the
# solids tests in the image.  The directory the library is installed in
# (docker/Dockerfile) and smlib::*release*, which names it, stay as they
# are: they do not follow usd-brep's releases, and a renamed directory
# would leave a host that keeps its library at the old path on its
# fallback kernel without a word.  PREFIX/runtime/VERSION, written
# below, says which release a library was built from.

set -e

TAG=v1.0.2
COMMIT=9701dd0cf4b8f4fe379290b3032e9407deb220df
SHA256=84853b63fa611c78a927e2dcfd4277669ff08028aa5c38474ea140238ce93889
SMLIB_DIR=${1:?usage: build-smlib-kernel.sh SMLIB_DIR [PREFIX]}
PREFIX=${2:-/opt/smlib}

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

# Say so in the build's log when upstream has a release newer than TAG.
# It reports only, and never stops a build (kernel/check-upstream).
bash "$SMLIB_DIR/kernel/check-upstream" || true

# The archive of the commit, not of the tag: a tag can be moved.
curl -fsSL -o "$work/usd-brep.tar.gz" \
     "https://github.com/NVIDIA-Omniverse/usd-brep/archive/${COMMIT}.tar.gz"
echo "${SHA256}  $work/usd-brep.tar.gz" | sha256sum -c -
tar xzf "$work/usd-brep.tar.gz" -C "$work" \
    "usd-brep-${COMMIT}/source/SMLib" "usd-brep-${COMMIT}/LICENSE"

make -C "$SMLIB_DIR/kernel" \
     SMLIB_SRC="$work/usd-brep-${COMMIT}/source/SMLib" OUT="$work/out" \
     -j "$(nproc)" all

mkdir -p "$PREFIX/runtime"
cp "$work/out/smlib64.so" "$PREFIX/runtime/"
cp "$SMLIB_DIR/NOTICE" "$PREFIX/runtime/NOTICE"
cp "$work/usd-brep-${COMMIT}/LICENSE" "$PREFIX/runtime/LICENSE"
echo "usd-brep ${TAG} ${COMMIT}" > "$PREFIX/runtime/VERSION"

echo "The smlib kernel library, from usd-brep ${TAG}, built into ${PREFIX}/runtime:"
ls -la "$PREFIX/runtime"
