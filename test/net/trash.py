#!/usr/bin/env python3
"""trash.py TORNADO: removing from the list leaves the files; the Trash takes them. Works under $HOME,
so that the files are on the volume of ~/.Trash, and removes only its own names from the Trash.
PORT (default 18100) and HTTP_PORT (18101) can be set in the environment."""
import os, shutil, subprocess, sys, tempfile, time
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from service import Engine

here = os.path.dirname(os.path.abspath(__file__))
home = os.path.expanduser("~")
trash_dir = os.path.join(home, ".Trash")
prefix = "tornado-trash-test-%d-" % os.getpid()
port = int(os.environ.get("PORT", 18100))
hport = int(os.environ.get("HTTP_PORT", 18101))
failed = 0


def check(name, ok):
    global failed
    print(("ok   " if ok else "FAIL ") + name, flush=True)
    failed += not ok


def in_trash(name):
    return os.path.exists(os.path.join(trash_dir, name))


def blob(path, n):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "wb") as f: f.write(os.urandom(n))


def torrent(work, name):
    out = os.path.join(work, name + ".torrent")
    h = subprocess.check_output([sys.executable, os.path.join(here, "mktorrent.py"), out, "16", "-", os.path.join(work, "dl", name)])
    return out, h.decode().strip()


def add(e, work, name):
    path, h = torrent(work, name)
    e.send(cmd="add", src=path, dir=os.path.join(work, "dl"))
    e.wait(lambda l: any(i["id"] == h and i["state"] in ("seed", "done") for i in l), 30)
    return h


def gone(e, h):
    e.wait(lambda l: all(i["id"] != h for i in l), 10)


def main():
    work = tempfile.mkdtemp(prefix=prefix, dir=home)
    dl = os.path.join(work, "dl")
    os.makedirs(dl)
    httpd = subprocess.Popen([sys.executable, os.path.join(here, "httpd.py"), str(hport), work],
                             stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    e = Engine(sys.argv[1], os.path.join(work, "state"), port)
    try:
        # several files in a folder
        a, b, c, d = (prefix + x for x in ("keep", "folder", "foreign", "single"))
        for n in (a, b, c):
            blob(os.path.join(dl, n, n + "-one.bin"), 40000)
            blob(os.path.join(dl, n, n + "-sub", "two.bin"), 30000)
        blob(os.path.join(dl, d), 50000)

        h = add(e, work, a)
        e.send(cmd="remove", id=h)
        gone(e, h)
        check("remove from the list leaves the files", os.path.exists(os.path.join(dl, a, a + "-sub", "two.bin")))

        h = add(e, work, b)
        e.send(cmd="trash", id=h)
        gone(e, h)
        check("trash moves the whole folder", not os.path.exists(os.path.join(dl, b)) and in_trash(b))

        h = add(e, work, c)
        blob(os.path.join(dl, c, "foreign.txt"), 100)
        e.send(cmd="trash", id=h)
        gone(e, h)
        check("trash leaves a foreign file in the folder",
              os.path.exists(os.path.join(dl, c, "foreign.txt"))
              and not os.path.exists(os.path.join(dl, c, c + "-one.bin"))
              and not os.path.exists(os.path.join(dl, c, c + "-sub"))
              and in_trash(c + "-one.bin"))

        h = add(e, work, d)
        e.send(cmd="trash", id=h)
        gone(e, h)
        check("trash moves a single file", not os.path.exists(os.path.join(dl, d)) and in_trash(d))

        # a magnet link without the description
        mh = "0123456789abcdef0123456789abcdef01234567"
        e.send(cmd="add", src="magnet:?xt=urn:btih:%s&dn=%s" % (mh, prefix + "magnet"), dir=dl)
        e.wait(lambda l: any(i["id"] == mh for i in l), 10)
        e.send(cmd="trash", id=mh)
        gone(e, mh)
        check("trash of a magnet link without files", True)

        # web downloads, 200 KB/s
        blob(os.path.join(work, prefix + "w1.bin"), 8_000_000)
        blob(os.path.join(work, prefix + "w2.bin"), 8_000_000)
        for n, act in ((prefix + "w1.bin", "remove"), (prefix + "w2.bin", "trash")):
            e.send(cmd="add", src="http://127.0.0.1:%d/slow/%s" % (hport, n), dir=dl)
            l = e.wait(lambda l: any(i["web"] and i["name"] == n and i["have"] > 0 for i in l), 20)
            it = e.item(n)
            part = it["path"]
            check("%s: the unfinished file is on the disk" % act, os.path.exists(part))
            e.send(cmd=act, id=it["id"])
            gone(e, it["id"])
            if act == "remove":
                check("remove from the list leaves an unfinished download", os.path.exists(part))
            else:
                check("trash moves an unfinished download", not os.path.exists(part) and in_trash(os.path.basename(part)))

        # the Trash cannot take the file: the transfer stays, paused
        n = prefix + "stay"
        blob(os.path.join(dl, n), 20000)
        h = add(e, work, n)
        os.chmod(dl, 0o555)
        e.send(cmd="trash", id=h)
        try:
            ev = e.event("notrash", 10)
        finally:
            os.chmod(dl, 0o755)
        check("notrash: the event names the transfer", ev["id"] == h and ev["name"] == n and ev["msg"] != "")
        e.wait(lambda l: any(i["id"] == h and i["state"] == "paused" for i in l), 5)
        check("notrash: the transfer stays, paused", True)
        check("notrash: the file stays", os.path.exists(os.path.join(dl, n)))
        e.send(cmd="remove", id=h, files=1)
        gone(e, h)
        check("remove with files deletes", not os.path.exists(os.path.join(dl, n)))

        # paused before the engine was started: it has not opened the files
        n = prefix + "paused"
        blob(os.path.join(dl, n), 20000)
        h = add(e, work, n)
        e.send(cmd="pause", id=h)
        e.wait(lambda l: any(i["id"] == h and i["state"] == "paused" for i in l), 5)
        e.quit()
        e = Engine(sys.argv[1], os.path.join(work, "state"), port)
        e.wait(lambda l: any(i["id"] == h for i in l), 10)
        e.send(cmd="remove", id=h, files=1)
        gone(e, h)
        check("remove with files deletes those of a torrent that was never resumed", not os.path.exists(os.path.join(dl, n)))

        # a file of the user under the torrent's name, while it is still being compared
        for act in ("remove", "trash"):
            n = prefix + "mine-" + act
            p = os.path.join(dl, n)
            blob(p, 1000000)
            with open(p, "ab") as f: f.write(bytes(150_000_000))
            tor, h = torrent(work, n)
            with open(p, "wb") as f: f.write(b"my own data " * 12_583_334)
            e.send(cmd="add", src=tor, dir=dl)
            e.wait(lambda l: any(i["id"] == h and i["state"] == "check" for i in l), 10)
            e.send(cmd=act, id=h, files=1)
            gone(e, h)
            check("%s: a file that may be the user's stays" % act, os.path.exists(p))
            if os.path.exists(p): os.unlink(p)
    finally:
        e.quit()
        httpd.kill()
        shutil.rmtree(work, ignore_errors=True)
        for n in os.listdir(trash_dir):
            if n.startswith(prefix):
                p = os.path.join(trash_dir, n)
                shutil.rmtree(p) if os.path.isdir(p) and not os.path.islink(p) else os.unlink(p)
    print("all passed" if not failed else "%d failed" % failed)
    sys.exit(1 if failed else 0)


main()
