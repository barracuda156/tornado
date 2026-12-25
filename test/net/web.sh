#!/bin/bash
# web.sh TORNADO: downloads from httpd.py
T=$1; cd "$(dirname "$0")"; W=$PWD; PY=${PYTHON:-python3}
export HOME=$W/homew; rm -rf homew getw; mkdir -p homew getw webroot
[ -f webroot/f.bin ] || openssl rand -out webroot/f.bin 100000000
[ -f webroot/s.bin ] || openssl rand -out webroot/s.bin 3000
[ -f webroot/g.bin ] || $PY -c "import sys; d=open('webroot/f.bin','rb').read(); open('webroot/g.bin','wb').write(d.translate(bytes(255^i for i in range(256))))"
: > webroot/empty.bin
$PY httpd.py 17300 webroot > httpd.log 2>&1 & S=$!
trap 'kill $S 2>/dev/null' EXIT
sleep 1.5
U=http://127.0.0.1:17300
go() { $T --listen 127.0.0.1 --no-dht -v -d getw "$@" 2>> web.log | tail -1; }
same() { if cmp "$2" "$3" && [ $(ls getw | wc -l) = 1 ]; then echo "ok   $1"; else echo "FAIL $1"; ls -l getw; fi; rm -rf getw; mkdir getw; }
: > web.log
for m in ok norange drop dropno two one chunked redir flaky; do
  s=$(date +%s); go $U/$m/f.bin; same "$m ($(($(date +%s)-s)) s)" webroot/f.bin getw/f.bin
done
go $U/changing/f.bin; same "changing" webroot/g.bin getw/f.bin
go $U/name/f.bin; same "name" webroot/f.bin "getw/naïve name.bin"
go $U/ok/s.bin; same "small" webroot/s.bin getw/s.bin
go $U/ok/empty.bin; same "empty" webroot/empty.bin getw/empty.bin
echo keep > getw/f.bin; go $U/ok/f.bin; cmp webroot/f.bin "getw/f (2).bin" && [ "$(cat getw/f.bin)" = keep ] && echo "ok   an existing file is kept"; rm -rf getw; mkdir getw
$T --listen 127.0.0.1 --no-dht -d getw $U/ok/missing.bin; echo "404: exit $? (1 expected)"; ls getw
rm -rf homew getw; mkdir homew getw
for sig in KILL INT KILL; do
  $T --listen 127.0.0.1 --no-dht -v -d getw $U/mid/f.bin > /dev/null 2>> web.log & p=$!
  sleep 3; kill -$sig $p; wait $p 2>/dev/null
done
go $U/mid/f.bin; same "killed and resumed" webroot/f.bin getw/f.bin
grep " mid " httpd.log | awk '{print $3, $5}'
