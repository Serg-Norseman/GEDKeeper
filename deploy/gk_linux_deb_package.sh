#!/bin/sh

APP_VER="$1"
# Repository root: derived from this script's location (deploy/),
# can be overridden by the GK_DEV_PATH environment variable.
DEV_PATH="${GK_DEV_PATH:-$(cd "$(dirname "$0")/.." && pwd)}"
PACK_PATH="gedkeeper-$APP_VER"

rm -f ~/gedkeeper_$APP_VER-1_amd64.deb

sh ./gk_linux_image.sh $APP_VER

cp -r $DEV_PATH/deploy/DEBIAN/ ~/$PACK_PATH/

cd ~/$PACK_PATH
find usr -type f -print0 | xargs -0 md5sum > DEBIAN/md5sums
INST_SIZE=$(du -sk usr | cut -f1)
sed -i "s/^Installed-Size:.*/Installed-Size: $INST_SIZE/" DEBIAN/control
cd ..

fakeroot dpkg-deb -b ~/$PACK_PATH/ .
