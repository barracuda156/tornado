#!/bin/bash
# resume.sh TORNADO: what may happen to the files between two runs
T=$1; cd "$(dirname "$0")"; W=$PWD; PY=${PYTHON:-python3}
rm -rf home get homes2; mkdir -p home get homes2
[ -f seed/mid.bin ] || openssl rand -out seed/mid.bin 60000000
$PY tracker.py 17000 > tracker.log 2>&1 & TR=$!
$PY mktorrent.py mid.torrent 512 http://127.0.0.1:17000/announce seed/mid.bin > /dev/null
HOME=$W/homes2 $T -s --listen 127.0.0.1 --no-dht -p 17102 -d seed mid.torrent > seed2.log 2>&1 & A=$!
trap 'kill $TR $A 2>/dev/null' EXIT
until grep -q ":17102" tracker.log; do sleep 0.5; done
export HOME=$W/home; S="home/Library/Application Support/Tornado/cli"
run() { $T --listen 127.0.0.1 --no-dht -p 17202 -v -d get "$@" mid.torrent 2> resume.log | tail -1; }
part() { rm -rf get home; mkdir get home; $T --listen 127.0.0.1 --no-dht -p 17202 --down 6000 -d get mid.torrent > /dev/null 2>&1 & p=$!; sleep 6; kill -${1:-INT} $p; wait $p 2>/dev/null; sleep 1.5; }
check() { if cmp seed/mid.bin "get/${2:-mid.bin}"; then echo "ok   $1"; else echo "FAIL $1"; fi; grep "checked" resume.log | sed 's/^/       /'; echo "       fetched again: $(grep -c 'is bad' resume.log) bad"; }
part; run; check "continue"
part; $PY - <<'E'
import glob, re
f = glob.glob("home/Library/*/Tornado/cli/*.item")[0]
b = open(f, "rb").read()
n = re.sub(rb"4:booti\d+e", b"4:booti1e", b).replace(b"5:cleani1e", b"5:cleani0e")
assert n != b
open(f, "wb").write(n)
E
run; check "after a system crash"
part; $PY -c "
f=open('get/mid.bin','r+b'); f.seek(0); f.write(b'x'*20000000)"; run; check "file damaged meanwhile"
part; $PY -c "
f=open('get/mid.bin','r+b'); f.truncate(3000000)"; run; check "file cut short"
part; rm get/mid.bin; run; ls get; run -c; check "missing files, checked again"
part KILL; : > "$S/$(ls "$S" | grep item)"; run; check "resume record lost"
rm -rf home get; mkdir home get; echo "my own file" > get/mid.bin; run; check "name in use" "mid (2).bin"; cat get/mid.bin
rm -rf home get; mkdir home get; $PY -c "
b=bytearray(open('seed/mid.bin','rb').read()); b[5000000]^=1; open('get/mid.bin','wb').write(b)"; run; check "complete file with one bad byte"
grep -c . tracker.log
