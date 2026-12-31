#!/usr/bin/env python3
"""crypt.py TORNADO: encrypted connections with ourselves, with Transmission and with peers that get it wrong.
Needs seed/small.bin and Transmission."""
import filecmp, hashlib, os, shutil, socket, struct, subprocess, sys, threading, time
os.chdir(os.path.dirname(os.path.abspath(__file__)))
import mse

T, work = os.path.abspath(sys.argv[1]), os.path.abspath("homek")
TR, SEED, LEECH, FAKE, TM, RPC = 17000, 17551, 17560, 17620, 17580, 17581
HTTP = "http://127.0.0.1:%d/announce" % TR
LEVELS = ["off", "allowed", "preferred", "required"]
SRC = "seed/small.bin"
failed, procs, done = 0, [], False

def check(name, ok, more=""):
    global failed
    print(("ok   " if ok else "FAIL ") + name, more if not ok else "", flush=True)
    failed += not ok

def home(n): d = work + "/" + n; os.makedirs(d, exist_ok=True); return dict(os.environ, HOME=d)

def run(*a, h="x", **k):
    p = subprocess.Popen(a, stdout=subprocess.DEVNULL, stderr=k.get("err", subprocess.DEVNULL), env=home(h))
    procs.append(p)
    return p

def torrent(kb, name="small.bin"):
    """Another name makes another torrent of the same data."""
    t, src = work + "/%s-%s.torrent" % (name, kb), work + "/data/" + name
    if not os.path.exists(src): os.symlink(os.path.abspath(SRC), src)
    h = subprocess.run([sys.executable, "mktorrent.py", t, str(kb), HTTP, src], capture_output=True, text=True).stdout.strip()
    return t, bytes.fromhex(h)

def fetch(t, level, timeout=60, *more):
    d = work + "/get"; shutil.rmtree(d, ignore_errors=True); os.makedirs(d); shutil.rmtree(work + "/leech", ignore_errors=True)
    t0 = time.time()
    try:
        r = subprocess.run([T, "--listen", "127.0.0.1", "--no-dht", "-p", str(LEECH), "-v", "--crypt", level, "-d", d, *more, t],
                           env=home("leech"), capture_output=True, text=True, timeout=timeout)
        ok, log = r.returncode == 0 and [filecmp.cmp(SRC, d + "/" + f, shallow=False) for f in os.listdir(d)] == [True], r.stderr
    except subprocess.TimeoutExpired as e: ok, log = False, (e.stderr or b"").decode()
    return ok, log, time.time() - t0

def wait_log(path, text, timeout=20):
    end = time.time() + timeout
    while time.time() < end:
        if text in open(path).read(): return True
        time.sleep(0.2)
    return False

def announce(h, port):
    import urllib.request
    urllib.request.urlopen(HTTP + "?info_hash=" + "".join("%%%02x" % b for b in h) + "&port=%d&left=0&event=started" % port).read()

shutil.rmtree(work, ignore_errors=True); os.makedirs(work + "/data")
data = open(SRC, "rb").read()
try:
    run(sys.executable, "tracker.py", str(TR)); time.sleep(1)

    # ---- Tornado with itself: each setting with each ----
    sets = [torrent(kb) for kb in (64, 128, 256, 512)]
    for k, level in enumerate(LEVELS):
        run(T, "-s", "--listen", "127.0.0.1", "--no-dht", "-v", "-p", str(SEED + k), "--crypt", level, "-d", "seed", sets[k][0], h="seed%d" % k,
            err=open(work + "/seed%d.log" % k, "w"))
    time.sleep(4)
    for a, one in enumerate(LEVELS):
        for b, two in enumerate(LEVELS):
            impossible = {a, b} == {0, 3}
            ok, log, t = fetch(sets[a][0], two, 8 if impossible else 40)
            check("seeder %s, we %s" % (one, two), ok != impossible, log[-600:])

    # ---- Transmission, encryption required ----
    t, h = torrent(1024)
    conf = work + "/tm"; os.makedirs(conf)
    run("transmission-daemon", "-f", "-g", conf, "-er", "-M", "-O", "-Y", "-T", "-i", "127.0.0.1", "-r", "127.0.0.1", "-p", str(RPC), "-P", str(TM), "-w", os.path.abspath("seed"))
    time.sleep(3)
    def remote(*a): return subprocess.run(["transmission-remote", "127.0.0.1:%d" % RPC, *a], capture_output=True, text=True).stdout
    remote("-a", t)
    for _ in range(40):
        if "100%" in remote("-l"): break
        time.sleep(1)
    time.sleep(2)
    for level in LEVELS:
        ok, log, s = fetch(t, level, 8 if level == "off" else 60)
        check("from Transmission, required; we %s" % level, ok != (level == "off"), log[-600:])
    remote("-t", "all", "-r"); time.sleep(1)
    os.makedirs(work + "/tget"); remote("-w", work + "/tget", "-a", t); time.sleep(3)
    run(T, "-s", "--listen", "127.0.0.1", "--no-dht", "-v", "-p", str(SEED + 5), "--crypt", "required", "-d", "seed", t, h="seedt", err=open(work + "/seedt.log", "w"))
    for _ in range(40):
        if "100%" in remote("-l"): break
        time.sleep(1)
    check("to Transmission, required on both sides", os.path.exists(work + "/tget/small.bin") and filecmp.cmp(SRC, work + "/tget/small.bin", shallow=False), remote("-l") + open(work + "/seedt.log").read()[-600:])

    # ---- strangers dial us, badly ----
    def hello(h, ident=b"-XX0000-abcdefghijkl"): return b"\x13BitTorrent protocol" + bytes(5) + b"\x10" + bytes(2) + h + ident
    def dialed(k, mode, provide=2):
        """Is our seeder's handshake received, through the chosen cipher?"""
        s = socket.create_connection(("127.0.0.1", SEED + k), 5); s.settimeout(6)
        try:
            c, sel = mse.dial(s, sets[k][1], hello(sets[k][1]), mode, provide)
            r = c.recv(68)
            n = struct.unpack(">I", c.recv(4))[0]; c.recv(n)
            return sel if r[28:48] == sets[k][1] and n < 1000 else 0
        except (ConnectionError, socket.timeout): return 0
        finally: s.close()
    for mode, want in ("", 2), ("pad512", 2), ("noia", 2), ("iasplit", 2), ("pad513", 0), ("badvc", 0), ("badskey", 0), ("badkey", 0):
        got = dialed(2, mode)
        check("dialed by %s: %s" % (mode or "a good one", "talks" if want else "closed"), got == want, got)
    check("offers both: RC4", dialed(2, "", 3) == 2)
    check("offers plain only: plain", dialed(2, "", 1) == 1)
    check("offers plain only, we require it: closed", dialed(3, "", 1) == 0)
    s = socket.create_connection(("127.0.0.1", SEED + 3)); s.sendall(hello(sets[3][1])); s.settimeout(5)
    try: r = s.recv(10)
    except ConnectionError: r = b""
    check("a plain one, we require encryption: closed", r == b"")

    # ---- we dial strangers ----
    def seeder(port, h, ps, mode, log):
        """Serves the whole file; how depends on the mode."""
        n = (len(data) + ps - 1) // ps
        l = socket.socket(); l.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1); l.bind(("127.0.0.1", port)); l.listen(5)
        def one(s):
            s.settimeout(30)
            try:
                first = s.recv(20, socket.MSG_PEEK | socket.MSG_WAITALL)
                plain = first == b"\x13BitTorrent protocol"
                log.append("plain" if plain else "encrypted")
                if plain or mode in ("hangup", "plainreply", "silent"):
                    if not plain:
                        if mode == "plainreply": s.sendall(hello(h))
                        if mode == "silent": time.sleep(25)
                        s.close(); return
                    c = mse.Conn(s); c.recv(68)
                else:
                    c = mse.answer(s, h, mode, {"wrongselect": 1, "plain": 1, "both": 3}.get(mode, 0))
                    log.append(c.provide); assert c.ia[:20] == b"\x13BitTorrent protocol"
                c.send(hello(h) + struct.pack(">IB", 1 + (n + 7) // 8, 5) + (((1 << n) - 1) << (-n % 8)).to_bytes((n + 7) // 8, "big") + struct.pack(">IB", 1, 1))
                while True:
                    k = struct.unpack(">I", c.recv(4))[0]
                    m = c.recv(k) if k else b""
                    if m[:1] == b"\6":
                        i, o, z = struct.unpack(">III", m[1:])
                        c.send(struct.pack(">IBII", 9 + z, 7, i, o) + data[i * ps + o:i * ps + o + z])
            except (ConnectionError, OSError, AssertionError, struct.error) as e: log.append(type(e).__name__)
        def loop():
            while True: threading.Thread(target=one, args=(l.accept()[0],), daemon=True).start()
        threading.Thread(target=loop, daemon=True).start()
    cases = [("", "preferred", True), ("pad512", "preferred", True), ("plain", "allowed", None), ("hangup", "preferred", True), ("plainreply", "preferred", True),
             ("silent", "preferred", True), ("hangup", "required", False), ("wrongselect", "required", False), ("both", "required", False),
             ("pad513", "required", False), ("badvc", "required", False)]
    for i, (mode, level, want) in enumerate(cases):
        kb = 32 << (i % 4)
        t, h = torrent(kb, "case%d.bin" % i)
        log = []; seeder(FAKE + i, h, kb * 1024, mode, log); announce(h, FAKE + i)
        ok, out, s = fetch(t, level, 60 if want else 7)
        if want is None: check("dial plain first when only allowed", ok and log[0] == "plain", (log, out[-500:]))
        else: check("we %s, dialing %s: %s" % (level, mode or "a good one", "talks" if want else "nothing"), ok == want, (log, out[-600:]))

    # ---- many strangers at once while a download runs ----
    # (they share an address with the download, so it must be connected before they come)
    base = fetch(sets[2][0], "required", 60, "--down", "1500")[2]
    halt = threading.Event()
    def flood():
        while not halt.is_set():
            try:
                s = socket.create_connection(("127.0.0.1", SEED + 2), 2); s.settimeout(0.3); s.sendall(os.urandom(96))
                try: s.recv(1)
                except OSError: pass
                s.close()
            except OSError: time.sleep(0.05)
    def later():
        time.sleep(2)
        for _ in range(30): threading.Thread(target=flood, daemon=True).start()
    threading.Thread(target=later, daemon=True).start()
    ok, log, t = fetch(sets[2][0], "required", 60, "--down", "1500"); halt.set()
    turned = open(work + "/seed2.log").read().count("too many handshakes")
    check("a flood of handshakes does not slow a transfer (%.1f s, alone %.1f s; %d turned away)" % (t, base, turned), ok and t < base * 1.2 + 0.5 and turned > 20, log[-500:])
    done = True
finally:
    for p in procs: p.kill()
    for p in procs: p.wait()
    if done and not failed: shutil.rmtree(work, ignore_errors=True)
sys.exit(failed > 0 or not done)
