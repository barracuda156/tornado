#!/usr/bin/env python3
"""evil.py PORT MODE TORRENT DATA TRACKERPORT: a peer that misbehaves
corrupt: flips bytes in every block   silent: unchokes, never sends   garbage: noise after the handshake
huge: announces an endless message    half: closes after 20 blocks    lazy: accepts, says nothing
wrongpiece: bad indexes and lengths   good: behaves (for comparison)
metasize: lies about the size of the metadata   metabad: sends wrong metadata   metasilent: sends none"""
import hashlib, os, re, socket, struct, sys, threading, urllib.parse, urllib.request
port, mode, tor, data, trk = int(sys.argv[1]), sys.argv[2], sys.argv[3], sys.argv[4], sys.argv[5]
raw = open(tor, "rb").read()
i = raw.index(b"4:info") + 6
info = raw[i:-1]
h = hashlib.sha1(info).digest()
ps = int(re.search(rb"12:piece lengthi(\d+)e", info)[1])
size = os.path.getsize(data)
n = (size + ps - 1) // ps
pid = b"-EV0001-" + os.urandom(12)

def rd(s, k):
    b = b""
    while len(b) < k:
        c = s.recv(k - len(b))
        if not c: raise EOFError
        b += c
    return b

def serve_meta(s):
    s.sendall(b"\x13BitTorrent protocol" + bytes(5) + b"\x10\0\0" + h + pid)
    total = len(info) * 5 if mode == "metasize" else len(info)
    def ext(k, d, tail=b""):
        s.sendall(struct.pack(">IBB", 2 + len(d) + len(tail), 20, k) + d + tail)
    ext(0, b"d1:md11:ut_metadatai3ee13:metadata_sizei%dee" % total)
    print("claimed", total, flush=True)
    while True:
        l = struct.unpack(">I", rd(s, 4))[0]
        if l == 0: continue
        m = rd(s, l)
        if m[0] != 20 or m[1] != 3 or mode == "metasilent": continue
        p = int(re.search(rb"5:piecei(\d+)e", m)[1])
        d = info[p * 16384:(p + 1) * 16384]
        if mode == "metabad": d = bytes(len(d))
        if len(d) < min(16384, total - p * 16384): ext(1, b"d8:msg_typei2e5:piecei%dee" % p)
        else: ext(1, b"d8:msg_typei1e5:piecei%de10:total_sizei%dee" % (p, total), d)

def serve(s):
    try:
        if mode.startswith("meta"): rd(s, 68); serve_meta(s)
        if mode == "lazy": rd(s, 10**9)
        rd(s, 68)
        s.sendall(b"\x13BitTorrent protocol" + bytes(8) + h + pid)
        if mode == "garbage": s.sendall(os.urandom(100000)); return
        if mode == "huge": s.sendall(b"\xff\xff\xff\xff" + bytes(1000)); rd(s, 10**9)
        bits = bytearray(b"\xff" * ((n + 7) // 8))
        if n % 8: bits[-1] = (0xff << (8 - n % 8)) & 0xff
        s.sendall(struct.pack(">IB", 1 + len(bits), 5) + bits)
        s.sendall(struct.pack(">IB", 1, 1))
        f = open(data, "rb"); k = 0
        while True:
            l = struct.unpack(">I", rd(s, 4))[0]
            if l == 0: continue
            m = rd(s, l)
            if m[0] != 6 or mode == "silent": continue
            p, o, c = struct.unpack(">III", m[1:13])
            f.seek(p * ps + o); b = bytearray(f.read(c)); k += 1
            if mode == "corrupt": b[k % c] ^= 0x55
            if mode == "half" and k > 20: s.close(); return
            if mode == "wrongpiece": p, o = [(n + 5, o), (p, o + 1), (0xffffffff, 0xffffffff), (p, 0x7fffffff)][k % 4]
            s.sendall(struct.pack(">IBII", 9 + len(b), 7, p, o) + b)
    except (EOFError, OSError): pass
    finally: s.close()

srv = socket.create_server(("127.0.0.1", port), backlog=20)
urllib.request.urlopen(f"http://127.0.0.1:{trk}/announce?info_hash={urllib.parse.quote(h)}&peer_id={pid.decode('latin1')[:8]}&port={port}&left=0&event=started").read()
print("ready", flush=True)
while True:
    s, _ = srv.accept()
    threading.Thread(target=serve, args=(s,), daemon=True).start()
