#!/usr/bin/env python3
"""mktorrent.py OUT.torrent PIECE_KB TRACKER[,TRACKER...] PATH [WEB_SERVER...]"""
import hashlib, os, sys

def enc(v):
    if isinstance(v, int): return b"i%de" % v
    if isinstance(v, str): v = v.encode()
    if isinstance(v, bytes): return b"%d:%s" % (len(v), v)
    if isinstance(v, list): return b"l" + b"".join(map(enc, v)) + b"e"
    return b"d" + b"".join(enc(k) + enc(v[k]) for k in sorted(v)) + b"e"

out, kb, trackers, path, *webs = sys.argv[1:]
ps = int(kb) * 1024
path = path.rstrip("/")
if os.path.isdir(path):
    files = sorted(os.path.join(d, f) for d, _, fs in os.walk(path) for f in fs)
else:
    files = [path]
h, buf = [], b""
for f in files:
    with open(f, "rb") as fh:
        while True:
            b = fh.read(ps - len(buf))
            if not b: break
            buf += b
            if len(buf) == ps:
                h.append(hashlib.sha1(buf).digest()); buf = b""
if buf: h.append(hashlib.sha1(buf).digest())
info = {"name": os.path.basename(path), "piece length": ps, "pieces": b"".join(h)}
if os.path.isdir(path):
    info["files"] = [{"length": os.path.getsize(f), "path": os.path.relpath(f, path).split("/")} for f in files]
else:
    info["length"] = os.path.getsize(path)
t = {"info": info, "created by": "mktorrent.py"}
tr = trackers.split(",") if trackers != "-" else []
if tr:
    t["announce"] = tr[0]
    if len(tr) > 1: t["announce-list"] = [[x] for x in tr]
if webs: t["url-list"] = webs[0] if len(webs) == 1 else webs
open(out, "wb").write(enc(t))
print(hashlib.sha1(enc(info)).hexdigest())
