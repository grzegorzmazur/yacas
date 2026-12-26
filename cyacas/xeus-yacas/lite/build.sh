#!/bin/bash
# Build yacas online: JupyterLite with the yacas kernel, both running in the
# browser.
#
# usage: build.sh <work directory>
#
# The result is <work directory>/site/out, for any static web server.
#
# Needs emcmake (Emscripten 4.0.9 or newer), cmake, ninja, git, and jupyter with
# the packages from requirements.txt.

set -euo pipefail

if [[ $# -ne 1 ]]; then
    echo "usage: $0 <work directory>" >&2
    exit 1
fi

lite_dir=$(cd "$(dirname "$0")" && pwd)
source_dir=$(cd "$lite_dir/../../.." && pwd)
mkdir -p "$1"
work_dir=$(cd "$1" && pwd)

# libraries for the kernel
prefix=$work_dir/prefix
# the kernel, in the layout of a conda environment
env_dir=$work_dir/env/yacas

# configure <source> <build> <install prefix> [cmake options]
configure () {
    local source=$1 build=$2 install=$3
    shift 3
    emcmake cmake -S "$source" -B "$build" -G Ninja \
        -DCMAKE_BUILD_TYPE=Release \
        -DCMAKE_INSTALL_PREFIX="$install" \
        -DCMAKE_PREFIX_PATH="$prefix" \
        -DCMAKE_FIND_ROOT_PATH="$prefix" \
        "$@"
}

# library <name> <repository> <tag> [cmake options]
library () {
    local name=$1 repository=$2 tag=$3
    shift 3
    local directory=$work_dir/$name-$tag
    if [[ -e "$directory/done" ]]; then
        return 0
    fi
    if [[ ! -e "$directory" ]]; then
        git -c advice.detachedHead=false clone --quiet --depth 1 --branch "$tag" "https://github.com/$repository" "$directory"
    fi
    configure "$directory" "$directory/build_wasm" "$prefix" "$@"
    cmake --build "$directory/build_wasm"
    cmake --install "$directory/build_wasm" > /dev/null
    touch "$directory/done"
    return 0
}

library json nlohmann/json v3.12.0 -DJSON_BuildTests=OFF
library xtl xtensor-stack/xtl 0.8.0
# the native kernel needs xeus 6, too
library xeus jupyter-xeus/xeus 6.2.2 -DXEUS_BUILD_SHARED_LIBS=OFF -DXEUS_BUILD_STATIC_LIBS=ON -DBUILD_TESTING=OFF
library xeus-lite jupyter-xeus/xeus-lite 5.0.0 -DXEUS_LITE_USE_SHARED_XEUS=OFF -DBUILD_TESTING=OFF

# xeus asks for this library, which Emscripten doesn't have, but it doesn't use
# it
printf '!<arch>\n' > "$prefix/lib/libutil.a"

configure "$source_dir" "$work_dir/yacas" "$env_dir" \
    -DCMAKE_EXE_LINKER_FLAGS="-L$prefix/lib" \
    -DENABLE_CYACAS_CONSOLE=OFF \
    -DENABLE_CYACAS_GUI=OFF \
    -DENABLE_CYACAS_XEUS=ON
cmake --build "$work_dir/yacas"
cmake --install "$work_dir/yacas" --component lite

# jupyterlite-xeus takes the names of packages and channels from this file, for
# the commands which install more packages
mkdir -p "$env_dir/conda-meta"
cat > "$env_dir/conda-meta/history" <<'EOF'
# cmd: micromamba create -c https://repo.prefix.dev/emscripten-forge-4x
# update specs: []
EOF

mkdir -p "$work_dir/site"
cp "$lite_dir/jupyter-lite.json" "$work_dir/site"
cd "$work_dir/site"
# what JupyterLite remembers of the previous run, which makes it leave out the
# settings
rm -f .jupyterlite.doit.db
jupyter lite build \
    --force \
    --contents "$lite_dir/files" \
    --output-dir out \
    --no-sourcemaps \
    --XeusAddon.prefix="$env_dir"
# the address of the previous version
cp "$lite_dir/yacas_online.html" out
