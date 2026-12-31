#!/bin/bash
# serve.sh TORNADO: aria2 fetches from us; many files; a full disk (Mac OS X only)
T=$1; cd "$(dirname "$0")"; W=$PWD; PY=${PYTHON:-python3}
$PY tracker.py 17000 > tracker.log 2>&1 & P=$!
H=http://127.0.0.1:17000/announce
[ -d seed/many ] || $PY -c "
import os
for i in range(400):
    d='seed/many/d%d' % (i % 20); os.makedirs(d, exist_ok=True)
    open(d + '/f%d.dat' % i, 'wb').write(os.urandom(1000 + 977 * i))"
$PY mktorrent.py many.torrent 256 $H seed/many > /dev/null
$PY mktorrent.py multi.torrent 64 $H seed/multi > /dev/null
M=$($PY mktorrent.py mid.torrent 512 $H seed/mid.bin)
rm -rf homes2 home get aget; mkdir homes2 home get aget
seed() { HOME=$W/homes2 $T -s --crypt allowed --listen 127.0.0.1 --no-dht -v -p 17102 -d seed "$@" > seed2.log 2>&1 & S=$!; }
trap 'kill $P $S 2>/dev/null; hdiutil detach /Volumes/TornadoTest -force > /dev/null 2>&1' EXIT
# aria2 opens connections encrypted, which takes it minutes on a slow machine: let us open them
fetch() { # HASH TORRENT SOURCE: aria2 knows no tracker, we announce it
  rm -rf aget; mkdir aget
  aria2c -q --enable-dht=false --bt-enable-lpd=false --seed-time=0 --interface=127.0.0.1 --listen-port=17111 -d aget "$3" & A=$!
  sleep 2
  $PY -c "import urllib.request, sys; h=sys.argv[1]; urllib.request.urlopen('$H?info_hash=' + ''.join('%' + h[i:i+2] for i in range(0, 40, 2)) + '&port=17111&left=1&event=started').read()" $1
  seed $2; wait $A; kill -INT $S; wait $S 2>/dev/null
}
$PY mktorrent.py mid-n.torrent 512 - seed/mid.bin > /dev/null; U=$($PY mktorrent.py multi-n.torrent 64 - seed/multi)
fetch $M mid.torrent mid-n.torrent; cmp seed/mid.bin aget/mid.bin && echo "ok   aria2 fetched a file from us"
fetch $U multi.torrent multi-n.torrent; diff -r seed/multi aget/multi && echo "ok   aria2 fetched several files from us"
fetch $M mid.torrent "magnet:?xt=urn:btih:$M"; cmp seed/mid.bin aget/mid.bin && echo "ok   aria2 fetched by magnet link from us"
: > tracker.log; seed many.torrent mid.torrent; until [ "$(grep -c ':17102' tracker.log)" -ge 2 ]; do sleep 0.5; done
export HOME=$W/home
s=$(date +%s); $T --listen 127.0.0.1 --no-dht -p 17202 -v -d get many.torrent 2> many.log | tail -1; diff -r seed/many get/many && echo "ok   400 files, $(($(date +%s)-s)) s"
which hdiutil > /dev/null || exit
hdiutil create -quiet -ov -size 40m -fs HFS+ -volname TornadoTest full.dmg && hdiutil attach -quiet full.dmg
$T --listen 127.0.0.1 --no-dht -p 17202 -d /Volumes/TornadoTest mid.torrent; echo "too large: exit $?"
rm -rf home; mkdir home
$PY mktorrent.py small.torrent 256 $H seed/small.bin > /dev/null
( sleep 1; $PY -c "
f=open('/Volumes/TornadoTest/filler','wb')
try:
  while 1: f.write(bytes(65536)); f.flush()
except OSError: pass" ) &
kill $S; HOME=$W/homes2 $T -s --crypt allowed --listen 127.0.0.1 --no-dht -p 17102 --up 1500 -d seed small.torrent > seed2.log 2>&1 & S=$!
sleep 1; $T --listen 127.0.0.1 --no-dht -p 17202 -d /Volumes/TornadoTest small.torrent; echo "filled up meanwhile: exit $?"
rm /Volumes/TornadoTest/filler; $T --listen 127.0.0.1 --no-dht -p 17202 -d /Volumes/TornadoTest small.torrent | tail -1; cmp seed/small.bin /Volumes/TornadoTest/small.bin && echo "ok   went on when there was room"
hdiutil detach -quiet /Volumes/TornadoTest; $T --listen 127.0.0.1 --no-dht -p 17202 -d /Volumes/TornadoTest small.torrent; echo "volume away: exit $?"; ls -d /Volumes/TornadoTest 2>&1
