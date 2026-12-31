#!/usr/bin/env python3
"""detail.py TORNADO: what the engine tells about peers and trackers of one transfer"""
import os, shutil, subprocess, sys, time
os.chdir(os.path.dirname(os.path.abspath(__file__)))
from service import Engine

work, failed = os.path.abspath("homed"), 0
def check(name, ok, more=""):
    global failed
    print(("ok   " if ok else "FAIL ") + name, more if not ok else "", flush=True)
    failed += not ok

shutil.rmtree(work, ignore_errors=True); os.makedirs(work + "/dl")
tr = subprocess.Popen([sys.executable, "tracker.py", "17000"], stdout=subprocess.DEVNULL)
e = s = None
try:
    time.sleep(1)
    http, udp = "http://127.0.0.1:17000/announce", "udp://127.0.0.1:17000/announce"
    h = subprocess.check_output([sys.executable, "mktorrent.py", "detail.torrent", "512", http + "," + udp, "seed/mid.bin"]).decode().strip()
    s = Engine(sys.argv[1], work + "/s", 17521)
    s.send(cmd="set", s={"up": 1000})
    s.send(cmd="add", src=os.path.abspath("detail.torrent"), dir=os.path.abspath("seed"))
    s.wait(lambda l: any(i["state"] == "seed" for i in l))
    time.sleep(2)
    e = Engine(sys.argv[1], work + "/e", 17522)
    e.send(cmd="add", src=os.path.abspath("detail.torrent"), dir=work + "/dl")
    e.wait(lambda l: any(i["have"] > 3000000 for i in l), 60)
    e.send(cmd="detail", id=h); d = e.event("detail")
    p = d["peers"]
    check("the peer", len(p) == 1 and p[0]["ip"] == "127.0.0.1" and p[0]["client"].startswith("Tornado") and p[0]["part"] == 1000 and p[0]["down"] > 100000, p)
    t = d["trackers"]
    check("the trackers", [x["url"] for x in t] == [http, udp] and all(x["ok"] and x["seeds"] == 3 and x["leechers"] == 4 and 0 < x["next"] <= 60 for x in t), t)
    check("the torrent", d["hash"] == h and d["piece"] == 524288 and d["pieces"] == 115 and not d["private"], {k: v for k, v in d.items() if k not in ("peers", "trackers")})
finally:
    for x in (e, s):
        if x: x.quit()
    tr.terminate(); shutil.rmtree(work, ignore_errors=True)
sys.exit(failed > 0)
