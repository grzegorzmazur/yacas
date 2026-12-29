#!/bin/bash
# Build the packages for macOS and Windows, depending on where this runs.
#
# usage: build.sh programs <manual> <output directory>
#        build.sh gui <manual> <output directory>
#
# "programs" makes the package with the console and the Jupyter kernel, "gui" the
# one with the graphical user interface. The manual is the directory singlehtml
# made by Sphinx.
#
# "programs" downloads vcpkg and builds the libraries for the kernel with it. They
# become part of the program. "gui" needs CMAKE_PREFIX_PATH with the directory of
# Qt from qt.io; on macOS it has both architectures.

set -euo pipefail

if [[ $# -ne 3 ]] || [[ $1 != programs && $1 != gui ]]; then
    sed -n '2,/^$/s/^# \{0,1\}//p' "$0" >&2
    exit 1
fi

part=$1
manual=$(cd "$2" && pwd)
mkdir -p "$3"
output=$(cd "$3" && pwd)
packaging_dir=$(cd "$(dirname "$0")" && pwd)
source_dir=$(cd "$packaging_dir/../.." && pwd)
version=$(sed -n 's/^project (yacas VERSION \([0-9.]*\).*/\1/p' "$source_dir/CMakeLists.txt")

vcpkg_version=2026.10.16
# the oldest macOS with everything C++23 needs
macos_version=13.3

work_dir=$source_dir/build-packages
rm -rf "$work_dir"
mkdir "$work_dir"

# windows paths with forward slashes, which every program understands
path () {
    local path=$1
    if command -v cygpath > /dev/null; then cygpath -m "$path"; else echo "$path"; fi
}

get_vcpkg () {
    git -c advice.detachedHead=false clone --quiet --depth 1 --branch "$vcpkg_version" \
        https://github.com/microsoft/vcpkg "$work_dir/vcpkg"
    if [[ -n ${WINDIR:-} ]]; then
        "$work_dir/vcpkg/bootstrap-vcpkg.bat" -disableMetrics
    else
        "$work_dir/vcpkg/bootstrap-vcpkg.sh" -disableMetrics
    fi
}

# programs <triplet> <install prefix> [cmake options]
# builds the programs in $work_dir/<triplet>/yacas
programs () {
    local triplet=$1 prefix=$2
    shift 2
    local directory=$work_dir/$triplet
    local options=(
        -DCMAKE_TOOLCHAIN_FILE="$(path "$work_dir/vcpkg/scripts/buildsystems/vcpkg.cmake")"
        -DVCPKG_TARGET_TRIPLET="$triplet"
        -DVCPKG_OVERLAY_TRIPLETS="$(path "$work_dir/triplets")"
        "$@"
    )
    mkdir -p "$directory/xeus" "$directory/xeus-zmq"
    "$work_dir/vcpkg/vcpkg" install --triplet "$triplet" --overlay-triplets "$(path "$work_dir/triplets")" \
        --clean-after-build openssl zeromq cppzmq nlohmann-json xtl boost-dll
    tar -xzf "$work_dir/xeus.tar.gz" -C "$directory/xeus" --strip-components=1
    tar -xzf "$work_dir/xeus-zmq.tar.gz" -C "$directory/xeus-zmq" --strip-components=1
    "$packaging_dir/xeus.sh" build "$(path "$directory")" "$(path "$directory/libs")" \
        -DXEUS_ZMQ_STATIC_DEPENDENCIES=ON "${options[@]}"
    cmake -S "$(path "$source_dir")" -B "$(path "$directory/yacas")" \
        -DCMAKE_BUILD_TYPE=Release \
        -DCMAKE_PREFIX_PATH="$(path "$directory/libs")" \
        -DCMAKE_INSTALL_PREFIX="$prefix" \
        -DENABLE_CYACAS_GUI=OFF \
        -DENABLE_CYACAS_XEUS=ON \
        -DBUILD_TESTING=ON \
        "${options[@]}"
    cmake --build "$(path "$directory/yacas")" --config Release --parallel
}

# everything the programs have besides themselves: add_documents <share/yacas> <triplet>
add_documents () {
    local directory=$1 triplet=$2 name
    mkdir -p "$directory/documentation" "$directory/licenses"
    cp -R "$manual" "$directory/documentation/singlehtml"
    cp "$source_dir/COPYING" "$directory/licenses/yacas.txt"
    cp "$source_dir/third_party/rubi/LICENSE" "$directory/licenses/rubi.txt"
    for name in xeus xeus-zmq; do
        cp "$work_dir/$triplet/$name/LICENSE" "$directory/licenses/$name.txt"
    done
    # Boost has many small libraries with the same license
    for name in openssl zeromq cppzmq nlohmann-json xtl boost-dll; do
        cp "$work_dir/vcpkg/installed/$triplet/share/$name/copyright" "$directory/licenses/$name.txt"
    done
}

programs_macos () {
    export CMAKE_GENERATOR=Ninja
    local root=$work_dir/root
    for arch in arm64 x86_64; do
        mkdir -p "$work_dir/triplets"
        cat > "$work_dir/triplets/yacas-${arch/x86_/x}.cmake" <<EOF
set(VCPKG_TARGET_ARCHITECTURE ${arch/x86_/x})
set(VCPKG_CRT_LINKAGE dynamic)
set(VCPKG_LIBRARY_LINKAGE static)
set(VCPKG_CMAKE_SYSTEM_NAME Darwin)
set(VCPKG_OSX_ARCHITECTURES $arch)
set(VCPKG_OSX_DEPLOYMENT_TARGET $macos_version)
EOF
        local triplet=yacas-${arch/x86_/x}
        programs "$triplet" /usr/local \
            -DCMAKE_OSX_ARCHITECTURES="$arch" -DCMAKE_OSX_DEPLOYMENT_TARGET="$macos_version"
        DESTDIR=$work_dir/root-$arch cmake --install "$work_dir/$triplet/yacas" --component app > /dev/null
    done

    # programs for both processors
    cp -R "$work_dir/root-arm64" "$root"
    for program in yacas xeus-yacas; do
        lipo -create -output "$root/usr/local/bin/$program" \
            "$work_dir/root-arm64/usr/local/bin/$program" "$work_dir/root-x86_64/usr/local/bin/$program"
        strip "$root/usr/local/bin/$program"
        codesign --force --sign - "$root/usr/local/bin/$program"
    done
    add_documents "$root/usr/local/share/yacas" yacas-arm64

    mkdir "$work_dir/pkg" "$work_dir/resources"
    pkgbuild --root "$root/usr/local" --install-location /usr/local \
        --identifier org.yacas.yacas --version "$version" "$work_dir/pkg/yacas.pkg"
    sed -e "s/@VERSION@/$version/" -e "s/@MACOS_VERSION@/$macos_version/" \
        "$packaging_dir/pkg/distribution.xml.in" > "$work_dir/distribution.xml"
    cp "$source_dir/COPYING" "$work_dir/resources/license.txt"
    cp "$packaging_dir/pkg/readme.html" "$work_dir/resources"
    productbuild --distribution "$work_dir/distribution.xml" --resources "$work_dir/resources" \
        --package-path "$work_dir/pkg" "$output/yacas-$version-macos.pkg"
}

programs_windows () {
    mkdir "$work_dir/triplets"
    local triplet=x64-windows-static name=yacas-$version
    local directory=$work_dir/$name
    # the runtime library of Visual C++ becomes part of the programs, too
    programs "$triplet" "$(path "$directory")" \
        -DCMAKE_POLICY_DEFAULT_CMP0091=NEW -DCMAKE_MSVC_RUNTIME_LIBRARY=MultiThreaded
    cmake --install "$(path "$work_dir/$triplet/yacas")" --config Release --component app > /dev/null
    add_documents "$directory/share/yacas" "$triplet"
    sed 's/$/\r/' "$packaging_dir/windows/README.txt" > "$directory/README.txt"
    (cd "$work_dir" && cmake -E tar cf "$(path "$output")/$name-win64.zip" --format=zip "$name")
}

gui_macos () {
    export CMAKE_GENERATOR=Ninja
    cmake -S "$source_dir" -B "$work_dir/gui" \
        -DCMAKE_BUILD_TYPE=Release \
        -DCMAKE_INSTALL_PREFIX="$work_dir/unused" \
        -DCMAKE_INSTALL_BUNDLE_PREFIX="$work_dir/dmg" \
        -DCMAKE_OSX_ARCHITECTURES="arm64;x86_64" \
        -DCMAKE_OSX_DEPLOYMENT_TARGET="$macos_version" \
        -DENABLE_CYACAS_CONSOLE=OFF -DBUILD_TESTING=OFF
    cmake --build "$work_dir/gui" --parallel
    cmake --install "$work_dir/gui" > /dev/null

    local app=$work_dir/dmg/yacas-gui.app
    mkdir -p "$app/Contents/Resources/documentation"
    cp -R "$manual" "$app/Contents/Resources/documentation/singlehtml"
    cp "$source_dir/COPYING" "$app/Contents/Resources/yacas-license.txt"
    cp "$source_dir/third_party/rubi/LICENSE" "$app/Contents/Resources/rubi-license.txt"
    # the added files change what is signed
    codesign --force --sign - "$app"
    codesign --verify --deep --strict "$app"
    ln -s /Applications "$work_dir/dmg/Applications"
    hdiutil create -volname "yacas $version" -srcfolder "$work_dir/dmg" -format UDZO -ov \
        "$output/yacas-gui-$version-macos.dmg"
}

gui_windows () {
    local name=yacas-gui-$version
    local directory=$work_dir/$name
    cmake -S "$(path "$source_dir")" -B "$(path "$work_dir/gui")" \
        -DCMAKE_INSTALL_PREFIX="$(path "$work_dir/installed")" \
        -DENABLE_CYACAS_CONSOLE=OFF -DBUILD_TESTING=OFF
    cmake --build "$(path "$work_dir/gui")" --config Release --parallel
    cmake --install "$(path "$work_dir/gui")" --config Release > /dev/null
    # without the headers and libraries
    mkdir "$directory"
    cp -R "$work_dir/installed/bin" "$work_dir/installed/share" "$directory"
    # the runtime library of Visual C++, which windeployqt leaves out
    cp "$work_dir"/gui/cyacas/yacas-gui/Release/*.dll "$directory/bin"
    mkdir -p "$directory/share/yacas/documentation" "$directory/share/yacas/licenses"
    cp -R "$manual" "$directory/share/yacas/documentation/singlehtml"
    cp "$source_dir/COPYING" "$directory/share/yacas/licenses/yacas.txt"
    cp "$source_dir/third_party/rubi/LICENSE" "$directory/share/yacas/licenses/rubi.txt"
    (cd "$work_dir" && cmake -E tar cf "$(path "$output")/$name-win64.zip" --format=zip "$name")
}

case "$(uname)" in
Darwin) system=macos ;;
MINGW* | MSYS*) system=windows ;;
*)
    echo "$0 is only for macOS and Windows" >&2
    exit 1
    ;;
esac

if [[ $part == programs ]]; then
    get_vcpkg
    "$packaging_dir/xeus.sh" fetch "$work_dir"
fi
"${part}_$system"
ls -l "$output"
