#!/bin/sh
# make-app.sh DESTDIR VERSION GUI ENGINE: puts Tornado.app into DESTDIR
set -e
here=$(cd "$(dirname "$0")" && pwd)
app="$1/Tornado.app/Contents"
mkdir -p "$app/MacOS" "$app/Resources"
sed "s/@VERSION@/$2/g" "$here/Info.plist.in" > "$app/Info.plist"
printf 'APPL????' > "$app/PkgInfo"
cp "$here/Tornado.icns" "$app/Resources/"
cp "$3" "$app/MacOS/Tornado"
cp "$4" "$app/MacOS/tornado-engine"
chmod 755 "$app/MacOS/Tornado" "$app/MacOS/tornado-engine"
