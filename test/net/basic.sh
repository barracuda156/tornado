#!/bin/bash
# basic.sh TORNADO: small transfers against aria2, on this machine only
# aria2 needs a minute for one encrypted handshake on a slow machine: dial it plain
T=$1; cd "$(dirname "$0")"; W=$PWD; PY=${PYTHON:-python3}
export HOME=$W/home; rm -rf home get; mkdir -p home get
$PY tracker.py 17000 > tracker.log 2>&1 & TR=$!
sleep 1
H=http://127.0.0.1:17000/announce; U=udp://127.0.0.1:17000/announce
$PY mktorrent.py multi.torrent 64 $H seed/multi
$PY mktorrent.py small-http.torrent 256 $H seed/small.bin > /dev/null
SM=$($PY mktorrent.py small.torrent 256 $U seed/small.bin)
aria2c -q -Z --interface=127.0.0.1 --enable-dht=false --bt-enable-lpd=false --seed-ratio=0 --check-integrity=true --listen-port=17101 -d seed multi.torrent small-http.torrent &
A=$!
trap 'kill $TR $A 2>/dev/null' EXIT
sleep 4
ok() { if "$@" > /dev/null 2>&1; then echo "ok   $N"; else echo "FAIL $N"; fi; }
N="multi-file, http tracker"; time $T --crypt allowed --listen 127.0.0.1 --no-dht -p 17201 -v -d get multi.torrent 2> multi.log; ok diff -r seed/multi get/multi
N="single file, udp tracker"; time $T --crypt allowed --listen 127.0.0.1 --no-dht -p 17201 -v -d get small.torrent 2> small.log; ok cmp seed/small.bin get/small.bin
rm -rf get; mkdir get
N="magnet link"; time $T --crypt allowed --listen 127.0.0.1 --no-dht -p 17201 -v -d get "magnet:?xt=urn:btih:$SM&dn=small&tr=udp%3A%2F%2F127.0.0.1%3A17000%2Fannounce" 2> magnet.log; ok cmp seed/small.bin get/small.bin
ls "home/Library/Application Support/Tornado/cli"
