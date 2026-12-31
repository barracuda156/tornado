#!/usr/bin/env python3
"""choose.py TORNADO: download some files of a torrent, choose others later, seed what is there.
Needs seed/multi, seed/many and aria2."""
import filecmp, os, shutil, subprocess, sys, time, urllib.request
os.chdir(os.path.dirname(os.path.abspath(__file__)))
from service import Engine, enc

T, work = os.path.abspath(sys.argv[1]), os.path.abspath("homes")
T_PORT, A_PORT, E_PORT, C_PORT, B_PORT = 17000, 17101, 17520, 17530, 17540
HTTP = "http://127.0.0.1:%d/announce" % T_PORT
failed, procs, done = 0, [], False

def check(name, ok, more=""):
    global failed
    print(("ok   " if ok else "FAIL ") + name, more if not ok else "", flush=True)
    failed += not ok

def run(*a, **k):
    p = subprocess.Popen(a, stdout=k.get("out", subprocess.DEVNULL), stderr=k.get("err", subprocess.DEVNULL), env=env, cwd=k.get("cwd"))
    procs.append(p)
    return p

# aria2 dials encrypted, and computes that for minutes on a slow machine: it is given no tracker
# and does not learn of us; we announce it and dial
def aria2(port, d, options, *torrents):
    return run("aria2c", "-q", "-Z", "--interface=127.0.0.1", "--enable-dht=false", "--bt-enable-lpd=false", "--listen-port=%d" % port, "-d", d,
               *options, *(t + ".n" for t in torrents))

def announce(t, port):
    h = hashes[t]
    urllib.request.urlopen(HTTP + "?info_hash=" + "".join("%" + h[k:k + 2] for k in range(0, 40, 2)) + "&port=%d&left=1&event=started" % port).read()

def cli(*a, timeout=120):
    r = subprocess.run([T, "--listen", "127.0.0.1", "--no-dht", "-p", str(C_PORT), "-v", "--crypt", "allowed", *a], env=env, capture_output=True, text=True, timeout=timeout)
    return r.returncode, r.stdout, r.stderr

def state(l, k): return l[k]["state"] if len(l) > k else ""

def tree(d):
    return sorted(os.path.relpath(os.path.join(p, f), d) for p, _, fs in os.walk(d) for f in fs)

def equal(d, files, of="seed/multi"):
    return all(filecmp.cmp(os.path.join(of, f), os.path.join(d, f), shallow=False) for f in files)

ZERO, B, C, U = "empty/zero.txt", "sub/b.bin", "sub/deep/c.bin", "sub/\u00fcn\u00ef.dat"
def names(l): return sorted(os.path.normpath(x).encode() for x in l)
def same(d, want):
    import unicodedata
    n = lambda l: sorted(unicodedata.normalize("NFC", x) for x in l)
    return n(tree(d)) == n(want)

shutil.rmtree(work, ignore_errors=True); os.makedirs(work + "/dl")
env = dict(os.environ, HOME=work + "/home"); os.makedirs(work + "/home")
multi, many = work + "/multi.torrent", work + "/many.torrent"
hashes = {}
for t, kb, d in (multi, "256", "seed/multi"), (many, "512", "seed/many"):
    hashes[t] = subprocess.run([sys.executable, "mktorrent.py", t, kb, HTTP, d], capture_output=True, text=True).stdout.strip()
    subprocess.run([sys.executable, "mktorrent.py", t + ".n", kb, "-", d], stdout=subprocess.DEVNULL)
e = None
try:
    run(sys.executable, "tracker.py", str(T_PORT), out=open(work + "/tracker.log", "w"))
    time.sleep(1)
    aria = aria2(A_PORT, "seed", ["--seed-ratio=0", "--check-integrity=true"], multi, many)
    time.sleep(6); announce(multi, A_PORT); announce(many, A_PORT)

    # ---- the command line ----
    code, out, _ = cli("--list", multi)
    check("--list", code == 0 and "    4    12.3 MB  sub/deep/c.bin" in out, out)
    d = work + "/dl/multi"
    code, out, err = cli("-d", work + "/dl", "--files", "3,5", multi)
    check("two files", code == 0 and same(d, [B, U]) and equal(d, tree(d)), (code, tree(d) if os.path.isdir(d) else None, err[-800:]))
    code, out, err = cli("-d", work + "/dl", "--files", "9", multi)
    check("no such file", code == 1 and "has only 5 files" in err, err)
    code, out, err = cli("-d", work + "/dl", multi)
    check("then all", code == 0 and same(d, tree("seed/multi")) and equal(d, tree("seed/multi")), (code, tree(d), err[-800:]))
    shutil.rmtree(d)
    code, out, err = cli("-d", work + "/dl", "--files", "*=skip,1-399=low,7=high", many)
    n = len(tree(work + "/dl/many"))
    check("399 of 400 files", code == 0 and n == 399, (code, n, err[-500:]))
    shutil.rmtree(work + "/dl/many")

    # ---- the engine: ask first ----
    log = open(work + "/engine.log", "w")
    os.makedirs(work + "/state"); open(work + "/state/settings", "wb").write(enc({"port": E_PORT, "crypt": 1}))
    def engine(): return Engine(T, work + "/state", E_PORT, args=["-v"], stderr=log)
    def lines(): log.flush(); return open(work + "/engine.log").read()
    e = engine()
    e.send(cmd="set", s={"dir": work + "/dl", "ratio": -1, "port": E_PORT})
    link = "magnet:?xt=urn:btih:%s&tr=%s" % (hashes[multi], HTTP)
    e.send(cmd="add", src=link, ask=1)
    i = e.event("choose", 30)["id"]
    e.wait(lambda l: state(l, 0) == "ask")
    check("a magnet link asks", os.listdir(work + "/dl") == [], os.listdir(work + "/dl"))
    e.send(cmd="files", id=i)
    f = e.event("files")
    check("the list of files", f["n"] == 5 and [x[1] for x in f["files"]] == [5000001, 0, 17, 12345678, 300000], f)
    e.quit(); e = engine()
    e.wait(lambda l: state(l, 0) == "ask"); check("it still asks after a restart", True)
    e.send(cmd="prio", id=i, set=[[0, 1 << 40, 0], [0, 0, 3], [2, 2, 1]])
    s = e.event("fstat")
    check("priorities", s["prio"] == "\x03\0\x01\0\0" and s["have"] == "\0" * 40, s)
    e.send(cmd="resume", id=i, dir=work + "/dl/other")
    e.wait(lambda l: state(l, 0) == "seed", 40)
    d = work + "/dl/other/multi"
    check("another folder", os.listdir(work + "/dl") == ["other"])
    check("the chosen files and the hidden one", same(d, ["a.bin", B, ".tornado.parts"]) and equal(d, ["a.bin", B]), tree(d))
    check("their size", e.items[0]["total"] == e.items[0]["have"] == 5000018, e.items)
    check("done is told once", e.event("done")["item"]["id"] == i and not [x for x in e.events if x["ev"] == "done"])
    e.send(cmd="fstat", id=i, rev=0); r = e.event("fstat")
    e.send(cmd="fstat", id=i, rev=r["rev"]); check("nothing new, nothing sent", "have" not in e.event("fstat"))

    # ---- seeding a part of it, some of it out of the hidden file ----
    aria.kill(); aria.wait()
    os.makedirs(work + "/two")
    code, out, err = cli("-d", work + "/two", "--files", "1,3", multi, timeout=40)
    check("served to another", code == 0 and equal(work + "/two/multi", ["a.bin", B]), (code, err[-1500:]))
    e.send(cmd="pause", id=i)
    b = aria2(B_PORT, work + "/aria", ["--seed-time=0", "--select-file=1,3"], multi)
    time.sleep(2); announce(multi, B_PORT)
    e.send(cmd="resume", id=i)
    code = b.wait(60)
    check("served to aria2", code == 0 and equal(work + "/aria/multi", ["a.bin", B]), code)
    aria = aria2(A_PORT, "seed", ["--seed-ratio=0", "--check-integrity=true"], multi, many)

    # ---- restarts ----
    time.sleep(6); e.proc.kill(); e.proc.wait()
    e = engine()
    e.wait(lambda l: state(l, 0) == "seed", 20)
    check("killed: nothing to check", "checked," not in lines(), lines()[-500:])
    e.send(cmd="pause", id=i); time.sleep(1)
    os.remove(d + "/.tornado.parts")
    e.send(cmd="resume", id=i); e.wait(lambda l: state(l, 0) == "seed", 40)
    check("without the hidden file: checked and fetched again", "checked, 19 of" in lines() and equal(d, ["a.bin", B]) and ".tornado.parts" in os.listdir(d), lines()[-500:])
    e.send(cmd="pause", id=i); time.sleep(1); os.rename(d + "/a.bin", d + "/x"); os.rename(d + "/sub", d + "/y")
    e.send(cmd="resume", id=i); e.wait(lambda l: state(l, 0) == "error"); check("missing files are missed", "missing" in e.items[0]["note"])
    os.rename(d + "/x", d + "/a.bin"); os.rename(d + "/y", d + "/sub")
    e.send(cmd="resume", id=i); e.wait(lambda l: state(l, 0) == "seed", 40); check("back again", True)

    # ---- more files ----
    e.send(cmd="prio", id=i, set=[[4, 4, 2]])
    e.wait(lambda l: state(l, 0) == "seed" and l[0]["total"] == 5300018, 40)
    check("one file more", equal(d, ["a.bin", B, U]) and not os.path.exists(d + "/sub/deep"), tree(d))
    e.send(cmd="prio", id=i, set=[[0, 4, 2]])
    e.wait(lambda l: state(l, 0) == "seed" and l[0]["total"] == 17645696, 60); time.sleep(6)
    check("all files, and no hidden one", same(d, tree("seed/multi")) and equal(d, tree("seed/multi")), tree(d))
    order = sorted(os.path.join(p, f) for p, _, fs in os.walk("seed/many") for f in fs)
    e_half = sum(os.path.getsize(f) for f in order[:200])
    e.send(cmd="add", src=many, ask=1); j = e.event("choose")["id"]
    e.send(cmd="prio", id=j, set=[[k, k, 0] for k in range(0, 200, 2)] + [[200, 399, 0]]); e.send(cmd="resume", id=j)
    e.wait(lambda l: state(l, 1) == "seed", 90)
    n, size = len(tree(work + "/dl/many")), os.path.getsize(work + "/dl/many/.tornado.parts")
    check("every second file of the first half", n == 101, (n, size))
    e.send(cmd="prio", id=j, set=[[0, 199, 2]]); e.wait(lambda l: state(l, 1) == "seed" and l[1]["total"] == l[1]["have"] == e_half); time.sleep(6)
    check("the others were there already", len(tree(work + "/dl/many")) in (200, 201) and equal(work + "/dl/many", [f for f in tree(work + "/dl/many") if f[0] != "."], "seed/many"), len(tree(work + "/dl/many")))
    e.send(cmd="prio", id=j, set=[[0, 1 << 40, 2]]); e.wait(lambda l: state(l, 1) == "down"); time.sleep(0.3)
    e.send(cmd="prio", id=j, set=[[0, 1 << 40, 0]]); e.wait(lambda l: state(l, 1) == "seed")
    e.send(cmd="prio", id=j, set=[[0, 1 << 40, 2]]); e.wait(lambda l: state(l, 1) == "down")
    e.wait(lambda l: state(l, 1) == "seed", 90); time.sleep(6)
    check("changed on the way", equal(work + "/dl/many", tree("seed/many"), "seed/many") and len(tree(work + "/dl/many")) == 400, len(tree(work + "/dl/many")))
    e.send(cmd="remove", id=j, files=1); e.wait(lambda l: len(l) == 1)
    check("deleted", not os.path.exists(work + "/dl/many"))
    check("no bad piece", "is bad" not in lines())
    check("quits", e.quit() == 0)
    done = True
finally:
    if e: e.quit()
    for p in procs: p.kill()
    for p in procs: p.wait()
    if done and not failed: shutil.rmtree(work, ignore_errors=True)
sys.exit(failed > 0 or not done)
