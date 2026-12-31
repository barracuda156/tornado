#!/usr/bin/env python3
"""links.py TORNADO: the engine gives a magnet link for a torrent and the address of a web download."""
import os, shutil, subprocess, sys, tempfile
from urllib.parse import parse_qs, urlsplit
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from service import Engine

here = os.path.dirname(os.path.abspath(__file__))
failed = 0


def check(name, ok):
    global failed
    print(("ok   " if ok else "FAIL ") + name, flush=True)
    failed += not ok


work = tempfile.mkdtemp(prefix="tornado-links-test-")
e = Engine(sys.argv[1], os.path.join(work, "state"), int(os.environ.get("PORT", 18100)))
try:
    name = "A&b+c d\u00e9\u20ac"
    os.makedirs(os.path.join(work, "dl"))
    with open(os.path.join(work, "dl", name), "wb") as f: f.write(os.urandom(30000))
    t = os.path.join(work, "x.torrent")
    h = subprocess.check_output([sys.executable, os.path.join(here, "mktorrent.py"), t, "16",
                                 "http://127.0.0.1:1/a?k=1&j=2,udp://127.0.0.1:2/b", os.path.join(work, "dl", name)]).decode().strip()
    e.send(cmd="add", src=t, dir=os.path.join(work, "dl"))
    e.wait(lambda l: any(i["id"] == h for i in l), 10)
    url = "http://127.0.0.1:1/some/file.bin"
    e.send(cmd="add", src=url, dir=os.path.join(work, "dl"))
    w = e.wait(lambda l: len(l) == 2, 10)
    wid = [i["id"] for i in w if i["web"]][0]

    e.send(cmd="links", ids=[h])
    ev = e.event("links")
    check("one link", len(ev["links"]) == 1)
    q = parse_qs(urlsplit(ev["links"][0]).query)
    check("magnet: hash", q["xt"] == ["urn:btih:" + h])
    check("magnet: name", q["dn"] == [name])
    check("magnet: trackers", q["tr"] == ["http://127.0.0.1:1/a?k=1&j=2", "udp://127.0.0.1:2/b"])
    e.send(cmd="links", ids=[wid, h, "nonexistent"])
    ev = e.event("links")
    check("several, in order, unknown ones left out", len(ev["links"]) == 2 and ev["links"][0] == url and ev["links"][1].startswith("magnet:?"))
finally:
    e.quit()
    shutil.rmtree(work, ignore_errors=True)
print("all passed" if not failed else "%d failed" % failed)
sys.exit(1 if failed else 0)
