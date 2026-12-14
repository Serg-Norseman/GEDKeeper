#!/bin/sh

APP_VER="$1"
DIR="$( cd "$( dirname "$0" )" && pwd )"

# Strip non-Linux native runtimes from the plugins build output before
# packing; the plugins folder goes into the sources tarball recursively
# (~0.5 GB of foreign platforms). linux-x64 keeps the real plugin natives;
# "linux" is kept for any arch-neutral ones. Missing folders are re-copied
# by the next build.
for entry in "$DIR"/../plugins/runtimes/*; do
    if [ -d "$entry" ]; then
        name="$(basename "$entry")"
        if [ "$name" != "linux-x64" ] && [ "$name" != "linux" ]; then
            rm -rf "$entry"
        fi
    fi
done

# Windows-only legacy Tesseract natives are dead weight on Linux.
rm -rf "$DIR/../plugins/x64" "$DIR/../plugins/x86"

rm -rf ~/rpmbuild/
mkdir -p ~/rpmbuild/BUILD
mkdir -p ~/rpmbuild/RPMS
mkdir -p ~/rpmbuild/SOURCES
mkdir -p ~/rpmbuild/SPECS
mkdir -p ~/rpmbuild/SRPMS

tar -zcf ~/rpmbuild/SOURCES/gedkeeper-$APP_VER.tar.gz -T "$DIR/rpm/gk_files.txt"
cp "$DIR/rpm/gedkeeper.spec" ~/rpmbuild/SPECS/gedkeeper.spec
cd ~/rpmbuild/SPECS/

# build from binary
rpmbuild -bb gedkeeper.spec

cd "$DIR"
