#!/bin/bash
# Build the packages for the version of Debian or Ubuntu in which this runs.
#
# usage: build.sh <yacas-version.tar.gz> <output directory>
#
# The output directory gets the packages and the source package, which can be
# built without a network. Runs as root, because it installs what the build
# needs.

set -euo pipefail

if [[ $# -ne 2 ]]; then
    sed -n '2,/^$/s/^# \{0,1\}//p' "$0" >&2
    exit 1
fi

tarball=$(realpath "$1")
mkdir -p "$2"
output=$(realpath "$2")
version=$(basename "$tarball" .tar.gz)
version=${version#yacas-}
. /etc/os-release

export DEBIAN_FRONTEND=noninteractive
apt-get update -qq
apt-get install -qq --no-install-recommends ca-certificates curl devscripts dpkg-dev equivs > /dev/null

work_dir=$(mktemp -d)
trap 'rm -rf "$work_dir"' EXIT
source_dir=$work_dir/yacas-$version

cp "$tarball" "$work_dir/yacas_$version.orig.tar.gz"
tar -xzf "$tarball" -C "$work_dir"
cp -R "$source_dir/cyacas/packaging/deb" "$source_dir/debian"
rm "$source_dir/debian/build.sh"

# xeus and xeus-zmq are additional tarballs of the source package
"$source_dir/cyacas/packaging/xeus.sh" fetch "$work_dir"
for name in xeus xeus-zmq; do
    mv "$work_dir/$name.tar.gz" "$work_dir/yacas_$version.orig-$name.tar.gz"
    mkdir "$source_dir/$name"
    tar -xzf "$work_dir/yacas_$version.orig-$name.tar.gz" -C "$source_dir/$name" --strip-components=1
done

cd "$source_dir"
export DEBFULLNAME="Grzegorz Mazur" DEBEMAIL=teoretyk@gmail.com
if [[ $(dpkg-parsechangelog -S Version) != "$version-1" ]]; then
    dch --newversion "$version-1" "New upstream release"
fi
# newer versions of the system get newer versions of the package
dch --local "~$ID$VERSION_ID." --distribution "$VERSION_CODENAME" --force-distribution "Build for $PRETTY_NAME"

mk-build-deps --install --remove --tool 'apt-get -qq --no-install-recommends --yes' debian/control > /dev/null
rm -f ./*.buildinfo ./*.changes
dpkg-buildpackage --unsigned-source --unsigned-changes

cp "$work_dir"/*.deb "$work_dir"/*.dsc "$work_dir"/*.debian.tar.* "$work_dir"/*.orig*.tar.gz "$output"
