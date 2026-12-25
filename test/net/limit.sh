#!/bin/bash
# limit.sh TORNADO: one limit for a torrent and a web download together
T=$1; cd "$(dirname "$0")"; W=$PWD; PY=${PYTHON:-python3}
$PY tracker.py 17000 > tracker.log 2>&1 & P=$!
$PY httpd.py 17300 webroot > httpd.log 2>&1 & P="$P $!"
$PY mktorrent.py mid.torrent 512 http://127.0.0.1:17000/announce seed/mid.bin > /dev/null
rm -rf homes2 home get; mkdir homes2 home get
HOME=$W/homes2 $T -s --listen 127.0.0.1 --no-dht -v -p 17102 -d seed mid.torrent > seed2.log 2>&1 & P="$P $!"
trap 'kill $P 2>/dev/null' EXIT
until grep -q ':17102' tracker.log; do sleep 0.5; done
export HOME=$W/home
for what in "mid.torrent" "http://127.0.0.1:17300/ok/f.bin" "mid.torrent http://127.0.0.1:17300/ok/f.bin"; do
  rm -rf home get; mkdir home get
  $T --down 2000 --listen 127.0.0.1 --no-dht -p 17202 -v -d get $what > limit.out 2>&1 & t=$!
  sleep 15; kill -INT $t; wait $t 2>/dev/null
  $PY - "$what" <<'E'
import glob, re, sys
n = 0
for f in glob.glob("home/Library/*/Tornado/cli/*.item"):
    b = open(f, "rb").read()
    m = re.search(rb"4:bits(\d+):", b)
    if m: n += sum(bin(c).count("1") for c in b[m.end():m.end() + int(m[1])]) * 524288
    else:
        parts = re.search(rb"5:partsl((?:li\d+ei\d+ee)*)e", b)[1]
        n += int(re.search(rb"4:nexti(\d+)e", b)[1]) - sum(int(y) - int(x) + 1 for x, y in re.findall(rb"li(\d+)ei(\d+)ee", parts))
print("%.0f KB/s of 2000: %s" % (n / 1024 / 15, sys.argv[1]))
E
done
