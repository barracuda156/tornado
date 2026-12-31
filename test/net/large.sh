#!/bin/bash
# large.sh TORNADO [MB]: one big file from aria2; killed, interrupted and resumed on the way
T=$1; MB=${2:-5000}; cd "$(dirname "$0")"; W=$PWD; PY=${PYTHON:-python3}
export HOME=$W/home; rm -rf home get; mkdir -p home get seed
[ -f seed/big.bin ] || $PY - $MB <<'E'
import subprocess, sys
p = subprocess.Popen("openssl enc -aes-128-ctr -K 00112233445566778899aabbccddeeff -iv 0 -in /dev/zero".split(), stdout=subprocess.PIPE)
with open("seed/big.bin", "wb") as f:
    for _ in range(int(sys.argv[1])): f.write(p.stdout.read(1 << 20))
p.kill()
E
[ -f big.torrent ] || $PY mktorrent.py big.torrent 4096 http://127.0.0.1:17000/announce seed/big.bin
$PY tracker.py 17000 > tracker.log 2>&1 & TR=$!
mkdir -p homes; HOME=$W/homes $T -s --listen 127.0.0.1 --no-dht -p 17101 -d seed big.torrent > seed.log 2>&1 &
A=$!
trap 'kill $TR $A 2>/dev/null' EXIT
until grep -q ":17101" tracker.log; do sleep 1; done
go() { $T --listen 127.0.0.1 --no-dht -p 17201 -v -d get "$@" big.torrent 2>> big.log | tail -1; }
: > big.log
D=${STEP:-15}
for sig in KILL INT KILL TERM; do
  go & sleep $D
  p=$(ps axo pid,command | grep "[-]p 17201 -v -d get" | awk '{print $1}' | head -1)
  echo "== $sig"; kill -$sig $p; wait %3 2>/dev/null; wait $! 2>/dev/null
  while ps axo command | grep -q "[-]p 17201 -v -d get"; do sleep 0.2; done
  ls -l get | tail -1
done
echo "== to the end"; time go
grep -c "is bad" big.log; grep "checked" big.log
cmp seed/big.bin get/big.bin && echo "ok   big file identical"

# the same from a web server alone, killed once
kill $A; rm -rf home get; mkdir -p home get
$PY mktorrent.py bigweb.torrent 4096 - seed/big.bin http://127.0.0.1:17330/ok/big.bin
$PY httpd.py 17330 seed > httpd.log 2>&1 & H=$!
trap 'kill $TR $H 2>/dev/null' EXIT; sleep 1
web() { $T --listen 127.0.0.1 --no-dht -p 17201 -v -d get bigweb.torrent 2>> bigweb.log | tail -1; }
: > bigweb.log
web & sleep $((D * 3)); kill -KILL $(ps axo pid,command | grep "[-]p 17201 -v -d get" | awk '{print $1}' | head -1); wait $!
time web
grep -c "is bad" bigweb.log
cmp seed/big.bin get/big.bin && echo "ok   big file from a web server identical"
rm -rf get home bigweb.torrent
