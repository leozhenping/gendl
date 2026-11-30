#!/bin/sh
# build-manifold.sh [PREFIX] -- build the Manifold library and its C
# binding into PREFIX (default /opt/manifold), for the Gendl images.
#
# Manifold (https://github.com/elalish/manifold, Apache License 2.0)
# does boolean operations on closed triangle meshes.  Gendl's
# manifold-mesh system calls it through libmanifoldc for united-mesh,
# subtracted-mesh and intersected-mesh.  No Debian release packages it,
# so the image's build stage compiles one pinned release from source
# and the runtime image takes PREFIX/runtime: the two shared libraries,
# the license and the version.
#
# Built without threads and without tests.  This release builds its C
# binding only together with its 2D cross-section part, which is not
# used here; that part is given its built-in backend, so nothing else is
# fetched and the libraries need only libstdc++.  Needs a C++17
# compiler, cmake, make, curl and sha256sum.
#
# To move to another release: change VERSION and SHA256 (sha256sum of
# the release's source archive) and run the regression suite in the
# image, mesh-booleans-test above all.

set -e

VERSION=3.5.5
SHA256=e4542acaa8852e7151928a78f908711bf30f4da5132c0f735f1ba739997e19d1
PREFIX=${1:-/opt/manifold}

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

curl -fsSL -o "$work/manifold.tar.gz" \
     "https://github.com/elalish/manifold/archive/refs/tags/v${VERSION}.tar.gz"
echo "${SHA256}  $work/manifold.tar.gz" | sha256sum -c -
tar xzf "$work/manifold.tar.gz" -C "$work"

cmake -S "$work/manifold-${VERSION}" -B "$work/build" \
      -DCMAKE_BUILD_TYPE=Release \
      -DCMAKE_INSTALL_PREFIX="$PREFIX" \
      -DBUILD_SHARED_LIBS=ON \
      -DMANIFOLD_CBIND=ON \
      -DMANIFOLD_TEST=OFF \
      -DMANIFOLD_PAR=OFF \
      -DMANIFOLD_CROSS_SECTION=ON \
      -DMANIFOLD_CROSS_SECTION_BACKEND=boolean2 \
      -DMANIFOLD_PYBIND=OFF \
      -DMANIFOLD_JSBIND=OFF \
      -DMANIFOLD_DOWNLOADS=OFF
cmake --build "$work/build" -j "$(nproc)"
cmake --install "$work/build"

# What a runtime image takes: the two libraries under the names their
# users ask for, the license and the version.
mkdir -p "$PREFIX/runtime"
cp -L "$PREFIX/lib/libmanifold.so.3" "$PREFIX/lib/libmanifoldc.so.3" "$PREFIX/runtime/"
cp "$work/manifold-${VERSION}/LICENSE" "$PREFIX/runtime/LICENSE"
echo "${VERSION}" > "$PREFIX/runtime/VERSION"

echo "Manifold ${VERSION} built into ${PREFIX}:"
find "$PREFIX" -name 'libmanifold*.so*' -exec ls -la {} \;
