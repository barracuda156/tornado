#!/usr/bin/env python3
"""turns.py TORNADO: how many download at once, in which order, and what a restart keeps.
Needs webroot/f.bin."""
import os, shutil, subprocess, sys, time
os.chdir(os.path.dirname(os.path.abspath(__file__)))
from service import Engine

work, port, hport = os.path.abspath("homeq"), 17510, 17310
failed = 0

def check(name, ok, more=""):
    global failed
    print(("ok   " if ok else "FAIL ") + name, more if not ok else "", flush=True)
    failed += not ok

busy = ("conn", "down", "retry")
def states(e): return [("run" if i["state"] in busy else i["state"]) for i in e.items]
def until(e, want, what, timeout=10):
    try: e.wait(lambda l: states(e) == want, timeout); check(what, True)
    except TimeoutError: check(what, False, states(e))

shutil.rmtree(work, ignore_errors=True); os.makedirs(work + "/dl")
httpd = subprocess.Popen([sys.executable, "httpd.py", str(hport), "webroot"], stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
e = None
try:
    time.sleep(1)
    e = Engine(sys.argv[1], work + "/state", port)
    e.send(cmd="set", s={"active": 2, "down": 100, "dir": work + "/dl"})
    check("the setting is kept", e.event("settings") and e.event("settings")["s"]["active"] == 2)
    for n in range(4): e.send(cmd="add", src="http://127.0.0.1:%d/slow/f.bin?%d" % (hport, n))
    until(e, ["run", "run", "wait", "wait"], "two run, two wait")
    a, b, c, d = [i["id"] for i in e.items]
    e.send(cmd="move", ids=[d], to="up")
    e.wait(lambda l: [i["id"] for i in l] == [a, b, d, c]); check("moved up", True)
    e.send(cmd="pause", id=a)
    until(e, ["paused", "run", "run", "wait"], "the next in order takes the free place")
    e.send(cmd="resume", id=a)
    until(e, ["wait", "run", "run", "wait"], "a resumed one waits for its turn")
    e.send(cmd="resume", id=c)
    until(e, ["wait", "run", "run", "run"], "a waiting one can be started at once")
    e.send(cmd="pause", id=a)
    until(e, ["paused", "run", "run", "run"], "a waiting one can be paused")
    e.send(cmd="resume", id=a); time.sleep(1)
    e.send(cmd="move", ids=[b, d], to="bottom")
    e.wait(lambda l: [i["id"] for i in l] == [a, c, b, d]); check("moved to the end", True)
    check("quits", e.quit() == 0)
    e = Engine(sys.argv[1], work + "/state", port)
    until(e, ["run", "run", "wait", "wait"], "after a restart the first in the list run")
    check("the order is kept", [i["id"] for i in e.items] == [a, c, b, d])
    e.send(cmd="set", s={"active": 0})
    until(e, ["run"] * 4, "without a limit all run")
finally:
    if e: e.quit()
    httpd.terminate(); httpd.wait(); shutil.rmtree(work, ignore_errors=True)
sys.exit(failed > 0)
