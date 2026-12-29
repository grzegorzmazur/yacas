#!/bin/bash
# Build the libraries of the Jupyter kernel, xeus and xeus-zmq, for the packages
# of yacas. They become part of the program xeus-yacas: Windows and macOS don't
# have them, and in Ubuntu only 26.10 has a version which is new enough.
#
# usage: xeus.sh fetch <directory>
#        xeus.sh build <directory> <prefix> [cmake options]
#
# "fetch" downloads the sources to xeus.tar.gz and xeus-zmq.tar.gz in the
# directory. "build" expects them unpacked in its subdirectories xeus and
# xeus-zmq, and installs static libraries in the prefix.
#
# Needs curl for "fetch"; cmake, nlohmann_json, cppzmq, libzmq and OpenSSL for
# "build". CMAKE_GENERATOR selects the build system.

set -euo pipefail

# the native kernel and yacas online (xeus-yacas/lite/build.sh) should use the
# same version of xeus
xeus_version=6.2.2
xeus_sha256=193db80de173dd5e5f215a5dd5941f4e5d8316a1babb64e808e98607d8fe3558
xeus_zmq_version=4.1.2
xeus_zmq_sha256=ba83e494e25fa01484a9e74ced1922036199d28ec5443565fafca08b561874a5

# sha256 <file>
sha256 () {
    local file=$1
    if command -v sha256sum > /dev/null; then
        sha256sum "$file"
    else
        shasum -a 256 "$file"
    fi | cut -d ' ' -f 1
}

# download <name> <version> <sha256> <directory>
download () {
    local name=$1 version=$2 checksum=$3 file=$4/$1.tar.gz
    curl --silent --show-error --fail --location --proto '=https' --retry 3 \
        --output "$file" "https://github.com/jupyter-xeus/$name/archive/refs/tags/$version.tar.gz"
    if [[ $(sha256 "$file") != "$checksum" ]]; then
        echo "$name-$version.tar.gz has the wrong checksum" >&2
        exit 1
    fi
}

# library <source> <prefix> [cmake options]
library () {
    local source=$1 prefix=$2
    shift 2
    cmake -S "$source" -B "$source-build" \
        -DCMAKE_BUILD_TYPE=Release \
        -DCMAKE_INSTALL_PREFIX="$prefix" \
        -DCMAKE_INSTALL_LIBDIR=lib \
        -DCMAKE_PREFIX_PATH="$prefix" \
        -DCMAKE_POSITION_INDEPENDENT_CODE=ON \
        "$@"
    cmake --build "$source-build" --config Release --parallel
    cmake --install "$source-build" --config Release > /dev/null
}

case "${1:-}" in
fetch)
    mkdir -p "$2"
    download xeus "$xeus_version" "$xeus_sha256" "$2"
    download xeus-zmq "$xeus_zmq_version" "$xeus_zmq_sha256" "$2"
    ;;
build)
    directory=$2 prefix=$3
    shift 3
    library "$directory/xeus" "$prefix" -DXEUS_BUILD_SHARED_LIBS=OFF "$@"
    # by default it takes the shared xeus, unless libzmq and OpenSSL are static,
    # too; a copy is changed because the sources of a Debian package must not be
    rm -rf "$directory/xeus-zmq-static"
    cp -R "$directory/xeus-zmq" "$directory/xeus-zmq-static"
    sed -i.orig 's/set(XEUS_TARGET_NAME xeus)/set(XEUS_TARGET_NAME xeus-static)/' "$directory/xeus-zmq-static/CMakeLists.txt"
    library "$directory/xeus-zmq-static" "$prefix" -DXEUS_ZMQ_BUILD_SHARED_LIBS=OFF "$@"
    ;;
*)
    sed -n '2,/^$/s/^# \{0,1\}//p' "$0" >&2
    exit 1
    ;;
esac
