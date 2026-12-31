#!/usr/bin/env python3
"""service.py TORNADO [STATE_DIR [PORT]]: run the engine, print its events as JSON lines, and send
the commands read from stdin, one per line: `cmd key=value ...` (a value that is a number is sent as one).

As a module:
    e = Engine(tornado, state_dir, port)
    e.send(cmd="add", src="/path/x.torrent", dir="/path")
    e.wait(lambda items: any(i["state"] == "seed" for i in items), 30)
    e.item("x")           # by id or name, from the last list
    e.event("notrash", 5) # the next event of this kind
    e.quit()
Strings are returned as str, keys too; a value that is not UTF-8 keeps its bytes as surrogate escapes."""
import json, os, struct, subprocess, sys, threading, time


def enc(v):
    if isinstance(v, bool): return b"i%de" % int(v)
    if isinstance(v, int): return b"i%de" % v
    if isinstance(v, str): v = v.encode("utf-8", "surrogateescape")
    if isinstance(v, bytes): return b"%d:%s" % (len(v), v)
    if isinstance(v, (list, tuple)): return b"l" + b"".join(map(enc, v)) + b"e"
    return b"d" + b"".join(enc(k) + enc(v[k]) for k in sorted(v)) + b"e"


def dec(s, i=0):
    c = s[i:i + 1]
    if c == b"i":
        j = s.index(b"e", i)
        return int(s[i + 1:j]), j + 1
    if c in (b"l", b"d"):
        l, i = [], i + 1
        while s[i:i + 1] != b"e":
            x, i = dec(s, i)
            l.append(x)
        return (l if c == b"l" else dict(zip(l[::2], l[1::2]))), i + 1
    j = s.index(b":", i)
    n = int(s[i:j])
    return s[j + 1:j + 1 + n].decode("utf-8", "surrogateescape"), j + 1 + n


class Engine:
    def __init__(self, tornado, state, port=18100, args=(), echo=False, stderr=None):
        self.echo = echo
        os.makedirs(state, exist_ok=True)
        self.proc = subprocess.Popen(
            [tornado, "--engine", "--state", state, "--listen", "127.0.0.1", "--no-dht", "-p", str(port), *args],
            stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=stderr)
        self.cond = threading.Condition()
        self.items, self.events, self.alive = [], [], True
        self.free = -1
        threading.Thread(target=self._read, daemon=True).start()

    def _read(self):
        out = self.proc.stdout
        while True:
            h = out.read(4)
            if len(h) < 4: break
            body = out.read(struct.unpack(">I", h)[0])
            ev, _ = dec(body)
            with self.cond:
                if self.echo and ev.get("ev") != "list": print(json.dumps(ev), flush=True)
                if ev.get("ev") == "list":
                    self.items = ev.get("items", [])
                    self.free = ev.get("free", -1)
                else:
                    self.events.append(ev)
                self.cond.notify_all()
        with self.cond:
            self.alive = False
            self.cond.notify_all()

    def send(self, **kw):
        b = enc(kw)
        self.proc.stdin.write(struct.pack(">I", len(b)) + b)
        self.proc.stdin.flush()

    def wait(self, cond, timeout=30):
        """Wait until cond(items) holds for the latest list; returns the list."""
        end = time.time() + timeout
        with self.cond:
            while not cond(self.items):
                left = end - time.time()
                if left <= 0 or not self.alive:
                    raise TimeoutError("condition not met; the list is %s" % json.dumps(self.items)[:2000])
                self.cond.wait(min(left, 0.5))
            return self.items

    def event(self, name, timeout=10):
        """Wait for the next event other than the list with ev == name, and take it."""
        end = time.time() + timeout
        with self.cond:
            while True:
                for e in self.events:
                    if e.get("ev") == name:
                        self.events.remove(e)
                        return e
                left = end - time.time()
                if left <= 0 or not self.alive:
                    raise TimeoutError("no %r event; got %s" % (name, self.events))
                self.cond.wait(min(left, 0.5))

    def item(self, key):
        with self.cond:
            for i in self.items:
                if key in (i.get("id"), i.get("name")): return i
        return None

    def quit(self, timeout=10):
        try:
            self.send(cmd="quit")
            self.proc.stdin.close()
        except (BrokenPipeError, ValueError):
            pass
        try:
            self.proc.wait(timeout)
        except subprocess.TimeoutExpired:
            self.proc.kill()
            self.proc.wait()
        return self.proc.returncode


def main():
    state = sys.argv[2] if len(sys.argv) > 2 else "state"
    e = Engine(sys.argv[1], state, int(sys.argv[3]) if len(sys.argv) > 3 else 18100, echo=True)
    for line in sys.stdin:
        w = line.split()
        if not w: continue
        kw = {k: (int(v) if v.lstrip("-").isdigit() else v) for k, v in (x.partition("=")[::2] for x in w[1:])}
        e.send(cmd=w[0], **kw)
    e.quit()


if __name__ == "__main__":
    main()
