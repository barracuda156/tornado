#!/bin/bash
# evil.sh TORNADO: one honest, slow seeder among peers that misbehave
T=$1; cd "$(dirname "$0")"; W=$PWD; PY=${PYTHON:-python3}
$PY tracker.py 17000 > tracker.log 2>&1 & P="$!"
$PY mktorrent.py mid.torrent 512 http://127.0.0.1:17000/announce seed/mid.bin > /dev/null
rm -rf homes2; mkdir homes2
HOME=$W/homes2 $T -s --listen 127.0.0.1 --no-dht -p 17102 --up 8000 -d seed mid.torrent > seed2.log 2>&1 & P="$P $!"
until grep -q ":17102" tracker.log; do sleep 0.5; done
trap 'kill $P 2>/dev/null' EXIT
port=17400
for m in corrupt silent garbage huge half lazy wrongpiece; do
  rm -rf home get; mkdir home get; port=$((port+1))
  $PY evil.py $port $m mid.torrent seed/mid.bin 17000 > evil.log 2>&1 & E=$!
  until grep -q ready evil.log; do sleep 0.2; done
  s=$(date +%s)
  HOME=$W/home $T --listen 127.0.0.1 --no-dht -p 17202 -v -d get mid.torrent > /dev/null 2> evil-$m.log
  grep -q ":17102 closed: sends" evil-$m.log && echo "FAIL $m: the honest peer was banned"
  cmp seed/mid.bin get/mid.bin && echo "ok   $m, $(($(date +%s)-s)) s, bad pieces $(grep -c 'is bad' evil-$m.log), $(grep ":$port closed" evil-$m.log | sed 's/.*closed: //' | sort | uniq -c | tr -s ' \n' ' ')"
  kill $E; wait $E 2>/dev/null
done
# magnet links: the misbehaving peer is there first, the honest one comes 4 s later
H=$($PY mktorrent.py mid16.torrent 16 http://127.0.0.1:17000/announce seed/mid.bin)
for m in metasize metabad metasilent; do
  rm -rf home get homes3; mkdir home get homes3; port=$((port+1))
  $PY evil.py $port $m mid16.torrent seed/mid.bin 17000 > evil.log 2>&1 & E=$!
  until grep -q ready evil.log; do sleep 0.2; done
  s=$(date +%s)
  HOME=$W/home $T --listen 127.0.0.1 --no-dht -p 17203 -v -d get "magnet:?xt=urn:btih:$H&tr=http://127.0.0.1:17000/announce" > /dev/null 2> evil-$m.log & D=$!
  sleep 4
  HOME=$W/homes3 $T -s --listen 127.0.0.1 --no-dht -p 17104 -d seed mid16.torrent > seed3.log 2>&1 & S=$!
  (sleep 90; kill $D 2>/dev/null) & K=$!
  wait $D 2>/dev/null; kill $K 2>/dev/null
  cmp seed/mid.bin get/mid.bin && echo "ok   $m, $(($(date +%s)-s)) s, $(grep ":$port closed" evil-$m.log | sed 's/.*closed: //' | sort | uniq -c | tr -s ' \n' ' ')"
  kill -INT $S; wait $S 2>/dev/null; kill $E; wait $E 2>/dev/null
done
