#!/usr/bin/env python3
"""pex.py TORNADO: does a seeding tornado tell one peer about another?
One peer dials it, one listens and is dialed, a third dials it and says where it listens."""
import os, re, socket, struct, subprocess, sys, threading, time, urllib.request, urllib.parse
os.chdir(os.path.dirname(os.path.abspath(__file__)))
PY = sys.executable
subprocess.run([PY, "mktorrent.py", "small.torrent", "256", "http://127.0.0.1:17000/announce", "seed/small.bin"], stdout=subprocess.DEVNULL)
raw = open("small.torrent", "rb").read()
import hashlib
h = hashlib.sha1(raw[raw.index(b"4:info") + 6:-1]).digest()
tracker = subprocess.Popen([PY, "tracker.py", "17000"], stdout=subprocess.DEVNULL)

def rd(s, k):
    b = b""
    while len(b) < k:
        c = s.recv(k - len(b))
        if not c: raise EOFError
        b += c
    return b

def talk(s, name, port, got):
    s.sendall(b"\x13BitTorrent protocol" + bytes(5) + b"\x10\0\0" + h + (b"-PX%s-" % name).ljust(20, b"x"))
    rd(s, 68)
    d = b"d1:md6:ut_pexi7ee%se" % (b"1:pi%de" % port if port else b"")
    s.sendall(struct.pack(">IBB", 2 + len(d), 20, 0) + d)
    try:
        while True:
            l = struct.unpack(">I", rd(s, 4))[0]
            m = rd(s, l) if l else b""
            if m[:2] == b"\x14\x07": got.append(m[2:])
    except (EOFError, OSError): pass

def peers(m, key):
    x = re.search(b"%d:%s(\\d+):" % (len(key), key), m)
    if not x: return set()
    v = m[x.end():x.end() + int(x[1])]
    return {(socket.inet_ntoa(v[i:i+4]), struct.unpack(">H", v[i+4:i+6])[0]) for i in range(0, len(v), 6)}

fail = 0
def check(what, ok):
    global fail
    print("ok  " if ok else "FAIL", what, flush=True); fail += not ok

try:
    time.sleep(1)
    srv = socket.create_server(("127.0.0.1", 17501))
    urllib.request.urlopen("http://127.0.0.1:17000/announce?info_hash=%s&port=17501&left=1&event=started" % urllib.parse.quote(h)).read()
    env = dict(os.environ, HOME=os.path.abspath("home"))
    subprocess.run(["rm", "-rf", "home"]); os.mkdir("home")
    t = subprocess.Popen([sys.argv[1], "-s", "--crypt", "allowed", "--listen", "127.0.0.1", "--no-dht", "-p", "17502", "-d", "seed", "small.torrent"], env=env, stdout=subprocess.DEVNULL)
    a, b, c = [], [], []
    s1, _ = srv.accept()
    threading.Thread(target=talk, args=(s1, b"AAAA", 0, a), daemon=True).start()
    s2 = socket.create_connection(("127.0.0.1", 17502))
    threading.Thread(target=talk, args=(s2, b"BBBB", 0, b), daemon=True).start()
    s3 = socket.create_connection(("127.0.0.1", 17502))
    threading.Thread(target=talk, args=(s3, b"CCCC", 17503, c), daemon=True).start()
    time.sleep(8)
    A, C = ("127.0.0.1", 17501), ("127.0.0.1", 17503)
    check("the dialed peer hears of the one that said its port", len(a) == 1 and peers(a[0], b"added") == {C})
    check("a silent dialer hears of both, once", len(b) == 1 and peers(b[0], b"added") == {A, C})
    check("nobody hears of itself", len(c) == 1 and peers(c[0], b"added") == {A})
    s3.shutdown(socket.SHUT_RDWR); s3.close()
    time.sleep(62)
    check("a peer that left is dropped", len(b) == 2 and peers(b[1], b"dropped") == {C} and not peers(b[1], b"added"))
finally:
    t.terminate(); t.wait(); tracker.terminate()
sys.exit(fail)
