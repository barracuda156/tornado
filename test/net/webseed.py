#!/usr/bin/env python3
"""webseed.py TORNADO: torrents whose files are on web servers, with and without peers."""
import filecmp, os, shutil, signal, subprocess, sys, time
os.chdir(os.path.dirname(os.path.abspath(__file__)))
from service import Engine

T, work = os.path.abspath(sys.argv[1]), os.path.abspath("homew")
HTTP, TRACKER, LEECH, SEED = 17330, 17000, 17730, 17731
U = "http://127.0.0.1:%d/" % HTTP
failed, procs, made = 0, [], 0
shutil.rmtree(work, ignore_errors=True); os.makedirs(work)
env = lambda h: dict(os.environ, HOME=os.path.join(work, h))

def check(name, ok, more=""):
    global failed
    print(("ok   " if ok else "FAIL ") + name, more if not ok else "", flush=True)
    failed += not ok

def torrent(path, *webs, kb=256, tracker="-"):
    global made
    made += 1
    t = "%s/%d.torrent" % (work, made)
    subprocess.run([sys.executable, "mktorrent.py", t, str(kb), tracker, path, *webs], check=True, stdout=subprocess.DEVNULL)
    return t

def requests(since=0): return open(work + "/httpd.log").read().splitlines()[since:]
def same(a, b):
    if os.path.isfile(a): return os.path.isfile(b) and filecmp.cmp(a, b, False)
    return subprocess.run(["diff", "-r", a, b], capture_output=True).returncode == 0

def start(t, d, *more, h="leech"):
    os.makedirs(os.path.join(work, h), exist_ok=True); os.makedirs(d, exist_ok=True)
    return subprocess.Popen([T, "--listen", "127.0.0.1", "--no-dht", "-p", str(LEECH), "-v", "-d", d, *more, t],
                            env=env(h), stdout=subprocess.DEVNULL, stderr=open(work + "/log", "a"))

def get(t, *more, timeout=60, fresh=True):
    """exit code (None: cut off), what it said, seconds, requests"""
    d = work + "/get"
    if fresh: shutil.rmtree(d, ignore_errors=True); shutil.rmtree(work + "/leech", ignore_errors=True)
    open(work + "/log", "w").close(); n = len(requests()); t0 = time.time()
    p = start(t, d, *more)
    try: code = p.wait(timeout)
    except subprocess.TimeoutExpired: p.send_signal(signal.SIGINT); p.wait(); code = None
    return code, open(work + "/log").read(), time.time() - t0, requests(n)

def seeder(t, *more, d="seed"):
    os.makedirs(work + "/s", exist_ok=True)
    p = subprocess.Popen([T, "-s", "--listen", "127.0.0.1", "--no-dht", "-p", str(SEED), "-d", d, *more, t], env=env("s"),
                         stdout=subprocess.DEVNULL, stderr=open(work + "/seedlog", "w"))
    procs.append(p); time.sleep(3)
    return p

def stop(p): p.send_signal(signal.SIGINT); p.wait()

try:
    procs.append(subprocess.Popen([sys.executable, "httpd.py", str(HTTP), "seed"], stdout=open(work + "/httpd.log", "w")))
    procs.append(subprocess.Popen([sys.executable, "tracker.py", str(TRACKER)], stdout=subprocess.DEVNULL))
    tr = "http://127.0.0.1:%d/announce" % TRACKER
    time.sleep(1)

    # ---- servers alone ----
    for name, path, web, kb, limit in [
        ("one file", "seed/mid.bin", "ok/mid.bin", 512, 20), ("one file, folder address", "seed/mid.bin", "ok/", 256, 20),
        ("a folder with odd names", "seed/multi", "ok", 64, 20), ("400 files", "seed/many", "ok/", 128, 60),
        ("cut after 3 MB each time", "seed/mid.bin", "drop/mid.bin", 1024, 90), ("a redirect", "seed/multi", "redir", 64, 20),
        ("every other request refused", "seed/mid.bin", "flaky/mid.bin", 512, 60), ("two connections at most", "seed/mid.bin", "two/mid.bin", 512, 20),
        ("a second connection refused", "seed/mid.bin", "one/mid.bin", 512, 90)]:
        code, log, s, reqs = get(torrent(path, U + web, kb=kb), timeout=limit)
        check("%s, %.1f s, %d requests" % (name, s, len(reqs)), code == 0 and same(path, work + "/get/" + os.path.basename(path)) and "is bad" not in log, (code, log[-600:]))
    code, log, s, reqs = get(torrent("seed/mid.bin", U + "norange/mid.bin"), timeout=8)
    check("a server without ranges is dropped", code is None and "cannot send parts" in log and len(reqs) <= 2, (code, log, reqs))
    code, log, s, reqs = get(torrent("seed/mid.bin", U + "ok/none.bin", U + "ok/mid.bin", kb=128), timeout=40)
    check("two addresses, one of them wrong", code == 0 and same("seed/mid.bin", work + "/get/mid.bin"), (code, log[-600:]))
    code, log, s, reqs = get(torrent("seed/multi", U + "ok", kb=32), "--files", "1,5", timeout=20)
    got = sorted(os.path.relpath(os.path.join(d, f), work + "/get") for d, _, fs in os.walk(work + "/get") for f in fs)
    names = sorted(os.path.relpath(os.path.join(d, f), "seed") for d, _, fs in os.walk("seed/multi") for f in fs)
    check("two of the files", code == 0 and [n for n in got if not n.startswith(".")] == [names[0], names[4]] and same("seed/" + names[0], work + "/get/" + names[0]) and same("seed/" + names[4], work + "/get/" + names[4]), (code, got, log[-500:]))

    # ---- limits ----
    code, log, s, reqs = get(torrent("seed/mid.bin", U + "ok/mid.bin", U + "mid/mid.bin", kb=512), "--down", "6000", timeout=40)
    check("limited to 6000 KB/s: %d KB/s" % (60000000 / 1024 / s), code == 0 and 5000 < 60000000 / 1024 / s < 6700, log[-300:])

    # ---- interrupted ----
    for sig in (signal.SIGINT, signal.SIGKILL):
        t = torrent("seed/mid.bin", U + "mid/mid.bin", kb=1024 if sig == signal.SIGINT else 512)
        shutil.rmtree(work + "/get", ignore_errors=True); shutil.rmtree(work + "/leech", ignore_errors=True)
        p = start(t, work + "/get")
        for _ in range(3): time.sleep(2.5); p.send_signal(sig); p.wait(); p = start(t, work + "/get")
        code = p.wait(60)
        check("%s three times" % sig.name, code == 0 and same("seed/mid.bin", work + "/get/mid.bin") and "is bad" not in open(work + "/log").read(), open(work + "/log").read()[-500:])

    # ---- with peers ----
    t = torrent("seed/mid.bin", U + "norange/mid.bin", kb=256, tracker=tr); s = seeder(t)
    code, log, sec, reqs = get(t, timeout=30); check("a peer does it when the server cannot", code == 0 and "cannot send parts" in log, (code, log[-500:])); stop(s)
    t = torrent("seed/multi", U + "changing", kb=256, tracker=tr); s = seeder(t, "--up", "3000")
    code, log, sec, reqs = get(t, timeout=60)
    check("wrong data: the server is dropped, the peer is not", code == 0 and same("seed/multi", work + "/get/multi") and log.count("is bad") == 1 and "sends wrong data" in log and "bad data" not in log, (code, log[-700:])); stop(s)
    for web, up, kb in (("mid", 3000, 1024), ("slow", 9000, 2048), ("mid", 200, 512), ("mid", 20, 2048)):
        t = torrent("seed/mid.bin", U + web + "/mid.bin", kb=kb, tracker=tr); s = seeder(t, "--up", str(up))
        code, log, sec, reqs = get(t, timeout=90)
        speed = {"mid": 2 * 3900, "slow": 2 * 195}[web] + up
        check("%s server and a peer with %d KB/s: %.1f s, %.1f s at best, %d requests" % (web, up, sec, 58594 / speed, len(reqs)),
              code == 0 and same("seed/mid.bin", work + "/get/mid.bin") and sec < 58594 / speed * 1.35 + 4, (code, log[-500:])); stop(s)

    # ---- a magnet link: the metadata from a peer that has nothing, the data from the server ----
    t = torrent("seed/multi", kb=128, tracker=tr); h = subprocess.run([sys.executable, "mktorrent.py", work + "/x", "128", tr, "seed/multi"], capture_output=True, text=True).stdout.strip()
    os.makedirs(work + "/empty", exist_ok=True); s = seeder(t, d=work + "/empty")
    code, log, sec, reqs = get("magnet:?xt=urn:btih:%s&tr=%s&ws=%s" % (h, tr, U + "ok"), timeout=30)
    check("a magnet link with a web server", code == 0 and same("seed/multi", work + "/get/multi"), (code, log[-500:])); stop(s)

    # ---- the engine: files chosen on the way, the address kept ----
    e = Engine(T, work + "/state", LEECH, stderr=open(work + "/elog", "w"))
    e.send(cmd="add", src=torrent("seed/multi", U + "slow", kb=16), dir=work + "/e"); os.makedirs(work + "/e", exist_ok=True)
    item = lambda l: next(iter(l), {})
    ok = e.wait(lambda l: item(l).get("have", 0) > 500000, 20)
    i = e.item("multi"); d = None
    e.send(cmd="prio", id=i["id"], set=[[0, 4, 0], [4, 4, 3]])
    e.wait(lambda l: item(l).get("total") == os.path.getsize("seed/" + names[4]) and item(l).get("have") == item(l).get("total"), 20)
    check("other files chosen on the way", item(e.items).get("have") == os.path.getsize("seed/" + names[4]) == item(e.items).get("total"), e.items)
    e.send(cmd="prio", id=i["id"], set=[[0, 4, 2]]); time.sleep(3); e.quit()
    e = Engine(T, work + "/state", LEECH, stderr=open(work + "/elog", "a"))
    e.send(cmd="detail", id=i["id"]); d = e.event("detail", 5)
    check("the address is kept", d and [w["url"] for w in d["webs"]] == [U + "slow"], d)
    e.wait(lambda l: item(l).get("have", 0) == item(l).get("total", -1), 90)
    check("complete after a restart", same("seed/multi", work + "/e/multi") and "is bad" not in open(work + "/elog").read(), (e.items, open(work + "/elog").read()[-500:]))
    e.quit()
finally:
    for p in procs: p.kill(); p.wait()
    if not failed: shutil.rmtree(work, ignore_errors=True)
sys.exit(failed > 0)
