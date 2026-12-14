#!/bin/sh

APP_VER="$1"
# Repository root: derived from this script's location (deploy/),
# can be overridden by the GK_DEV_PATH environment variable.
DEV_PATH="${GK_DEV_PATH:-$(cd "$(dirname "$0")/.." && pwd)}"
PACK_PATH="gedkeeper-$APP_VER/$2"
BIN_PATH="$PACK_PATH/usr/bin"
LIB_PATH="$PACK_PATH/usr/lib/gedkeeper"
EXT_PATH="$LIB_PATH/externals"

rm -rf ~/$PACK_PATH

mkdir -p ~/$PACK_PATH
mkdir -p ~/$BIN_PATH
mkdir -p ~/$LIB_PATH
mkdir -p ~/$EXT_PATH
mkdir -p ~/$PACK_PATH/usr/share/applications
mkdir -p ~/$PACK_PATH/usr/share/pixmaps
mkdir -p ~/$PACK_PATH/usr/share/mime/packages
mkdir -p ~/$PACK_PATH/usr/share/metainfo/

cp $DEV_PATH/deploy/gk_run.sh ~/$BIN_PATH
chmod a+x ~/$BIN_PATH/gk_run.sh

cp $DEV_PATH/deploy/gedkeeper.png ~/$LIB_PATH
cp $DEV_PATH/deploy/gedkeeper.png ~/$PACK_PATH/usr/share/pixmaps
cp $DEV_PATH/deploy/gedkeeper.desktop ~/$PACK_PATH/usr/share/applications
cp $DEV_PATH/deploy/application-x-gedkeeper.xml ~/$PACK_PATH/usr/share/mime/packages
cp $DEV_PATH/deploy/gedkeeper.appdata.xml ~/$PACK_PATH/usr/share/metainfo/

cp $DEV_PATH/LICENSE ~/$LIB_PATH

# Strip non-Linux native runtimes from the plugins build output before
# copying; the folder packs recursively (~0.5 GB of foreign platforms).
# linux-x64 keeps the real plugin natives; "linux" is kept for any
# arch-neutral ones. Missing folders are re-copied by the next build.
for entry in "$DEV_PATH"/plugins/runtimes/*; do
    if [ -d "$entry" ]; then
        name="$(basename "$entry")"
        if [ "$name" != "linux-x64" ] && [ "$name" != "linux" ]; then
            rm -rf "$entry"
        fi
    fi
done

# Windows-only legacy Tesseract natives are dead weight on Linux.
rm -rf "$DEV_PATH/plugins/x64" "$DEV_PATH/plugins/x86"

cp -r $DEV_PATH/bin/ ~/$LIB_PATH/
cp -r $DEV_PATH/plugins/ ~/$LIB_PATH/

cp -r $DEV_PATH/backgrounds/ ~/$LIB_PATH/
cp -r $DEV_PATH/externals/ ~/$LIB_PATH/
cp -r $DEV_PATH/locales/ ~/$LIB_PATH/
cp -r $DEV_PATH/samples/ ~/$LIB_PATH/
cp -r $DEV_PATH/scripts/ ~/$LIB_PATH/
cp -r $DEV_PATH/themes/ ~/$LIB_PATH/

find ~/$LIB_PATH/bin -type f -iname "*.dll" -exec chmod -x {} \;
if [ -f ~/$LIB_PATH/bin/GEDKeeper3 ]; then
    chmod +x ~/$LIB_PATH/bin/GEDKeeper3
fi
find ~/$LIB_PATH/plugins -type f -exec chmod -x '{}' \;

find ~/$LIB_PATH/backgrounds -type f -exec chmod -x '{}' \;
find ~/$LIB_PATH/externals -type f -exec chmod -x '{}' \;
find ~/$LIB_PATH/locales -type f -exec chmod -x '{}' \;
find ~/$LIB_PATH/samples -type f -exec chmod -x '{}' \;
find ~/$LIB_PATH/scripts -type f -exec chmod -x '{}' \;
find ~/$LIB_PATH/themes -type f -exec chmod -x '{}' \;

chmod -x ~/$LIB_PATH/LICENSE
chmod -x ~/$LIB_PATH/gedkeeper.png
chmod -x ~/$PACK_PATH/usr/share/pixmaps/gedkeeper.png
chmod -x ~/$PACK_PATH/usr/share/applications/gedkeeper.desktop
chmod -x ~/$PACK_PATH/usr/share/mime/packages/application-x-gedkeeper.xml
chmod -x ~/$PACK_PATH/usr/share/metainfo/gedkeeper.appdata.xml
