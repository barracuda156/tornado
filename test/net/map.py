#!/usr/bin/env python3
"""map.py TORNADO: ask fake routers on this machine to open the port. The real one is never asked."""
import http.server, os, re, shutil, socket, struct, sys, threading, time
os.chdir(os.path.dirname(os.path.abspath(__file__)))
from service import Engine, enc

T, work = os.path.abspath(sys.argv[1]), os.path.abspath("homep")
PORT, PMP, SSDP, HTTP, OTHER, TRACKER = 17710, 17721, 17722, 17723, 17724, 17000
failed = 0

def check(name, ok, more=""):
    global failed
    print(("ok   " if ok else "FAIL ") + name, more if not ok else "", flush=True)
    failed += not ok

class Router:
    """NAT-PMP in mode `pmp`, UPnP in mode `igd`; None: does not answer."""
    def __init__(self, pmp, igd):
        self.log, self.alive = [], True
        self.pmp, self.igd, self.socks = pmp, igd, []
        if pmp: self.udp(PMP, self.on_pmp)
        if igd: self.udp(SSDP, self.on_ssdp); self.web(HTTP); self.web(OTHER)
    def udp(self, port, f):
        s = socket.socket(socket.AF_INET, socket.SOCK_DGRAM); s.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        s.bind(("127.0.0.1", port)); s.settimeout(0.2); self.socks.append(s)
        def loop():
            while self.alive:
                try: d, a = s.recvfrom(2048)
                except socket.timeout: continue
                except OSError: return
                for r in f(d): s.sendto(r, a)
        threading.Thread(target=loop, daemon=True).start()
    def on_pmp(self, d):
        if self.pmp == "silent": self.log.append("pmp ignored"); return []
        if d == b"\0\0": return [struct.pack(">BBHI4B", 0, 128, 0, 9, 203, 0, 113, 5)]
        _, op, _, inner, outer, life = struct.unpack(">BBHHHI", d)
        self.log.append(("pmp unmap" if life == 0 else "pmp map %d->%d" % (outer, inner)))
        ok = lambda ext, t: struct.pack(">BBHIHHI", 0, 130, 0, 9, inner, ext, t)
        if life == 0: return [ok(0, 0)]
        if self.pmp == "other": return [ok(outer + 1000 if outer == inner else outer, life)]
        if self.pmp == "refuse": return [struct.pack(">BBHIHHI", 0, 130, 2, 9, inner, 0, 0)]
        if self.pmp == "pcp": return [struct.pack(">BBHI", 0, 130, 1, 9)]
        if self.pmp == "short": return [ok(outer, 4)]      # Tornado takes it as two minutes
        if self.pmp == "junk": return [b"", os.urandom(16), b"\0\x82" + os.urandom(40), ok(outer, life)[:15], struct.pack(">BBHIHHI", 0, 130, 0, 9, inner + 1, 7, life), ok(outer, life)]
        return [ok(outer, life)]
    def on_ssdp(self, d):
        self.log.append("search " + re.search(rb"ST: (\S+)", d)[1].decode().split(":")[-2 if b"IGD" in d else -1])
        if not d.startswith(b"M-SEARCH * HTTP/1.1\r\n") or not d.endswith(b"\r\n\r\n"): self.log.append("BAD SEARCH")
        port = OTHER if self.igd == "other port" else HTTP
        host = "10.99.99.99" if self.igd == "elsewhere" else "127.0.0.1"
        return [b"garbage\0\xff", ("HTTP/1.1 200 OK\r\nCACHE-CONTROL: max-age=100\r\nLocation: http://%s:%d/d/desc.xml\r\n\r\n" % (host, port)).encode()]
    def web(self, port):
        router = self
        class H(http.server.BaseHTTPRequestHandler):
            def reply(self, code, body, *headers):
                self.send_response(code)
                for k, v in headers: self.send_header(k, v)
                self.send_header("Content-Length", str(len(body))); self.end_headers()
                try: self.wfile.write(body)
                except OSError: pass
            def do_GET(self):
                router.log.append("GET " + self.path)
                if router.igd == "redirect" and self.path == "/d/desc.xml": return self.reply(302, b"", ("Location", "http://127.0.0.1:%d/stolen" % OTHER))
                if router.igd == "huge": return self.reply(200, b"<root>" + b"x" * 1000000)
                if router.igd == "broken": return self.reply(200, b"<root><service><serviceType>urn:schemas-upnp-org:service:WANIPConnection:1</serviceType><controlURL>")
                kind = "WANPPPConnection:1" if router.igd == "ppp" else "WANIPConnection:1"
                url = "ctl" if router.igd == "relative" else "/ctl"
                self.reply(200, ("<?xml version='1.0'?><root><device><serviceList><service><serviceType>urn:schemas-upnp-org:service:%s</serviceType>"
                                 "<controlURL>%s</controlURL></service></serviceList></device></root>" % (kind, url)).encode())
            def do_POST(self):
                body = self.rfile.read(int(self.headers["Content-Length"])).decode()
                arg = lambda n: re.search("<%s>(.*?)</%s>" % (n, n), body)[1]
                action = self.headers["SOAPAction"].strip('"').split("#")
                assert "<u:%s xmlns:u=\"%s\">" % (action[1], action[0]) in body
                fault = lambda n: self.reply(500, ("<s:Envelope><s:Body><s:Fault><detail><UPnPError><errorCode>%d</errorCode></UPnPError></detail></s:Fault></s:Body></s:Envelope>" % n).encode())
                if action[1] == "GetExternalIPAddress": return self.reply(200, b"<NewExternalIPAddress>203.0.113.5</NewExternalIPAddress>")
                if action[1] == "DeletePortMapping": router.log.append("unmap " + arg("NewExternalPort")); return self.reply(200, b"<ok/>")
                ext, life = arg("NewExternalPort"), arg("NewLeaseDuration")
                router.log.append("map %s->%s:%s %s %s" % ("same" if ext == str(PORT) else "random", arg("NewInternalClient"), arg("NewInternalPort"), life, self.path))
                if router.igd == "conflict" and ext == str(PORT): return fault(718)
                if router.igd == "permanent" and life != "0": return fault(725)
                if router.igd == "refuse": return fault(606)
                self.reply(200, b"<s:Envelope/>")
            def log_message(self, *a): pass
        s = http.server.ThreadingHTTPServer(("127.0.0.1", port), H); s.daemon_threads = True; self.socks.append(s)
        threading.Thread(target=s.serve_forever, daemon=True).start()
    def close(self):
        self.alive = False
        for s in self.socks:
            if hasattr(s, "shutdown") and not isinstance(s, socket.socket): s.shutdown(); s.server_close()
            else: s.close()


def engine(fake=True, args=(), settings={}):
    shutil.rmtree(work, ignore_errors=True); os.makedirs(work + "/state"); os.makedirs(work + "/dl")
    open(work + "/state/settings", "wb").write(enc({"port": PORT, "dir": work + "/dl", **settings}))
    more = ["--gateway", "127.0.0.1:%d:%d" % (PMP, SSDP)] if fake else []
    return Engine(T, work + "/state", PORT, args=["-v", *more, *args], stderr=open(work + "/log", "w"))

def log(): return open(work + "/log").read()
def wait(f, t=12):
    end = time.time() + t
    while time.time() < end:
        if f(): return True
        time.sleep(0.1)
    return f()

def case(name, pmp, igd, want, then=None, timeout=12, quits=None):
    r = Router(pmp, igd); e = engine()
    try:
        t0 = time.time()
        ok = wait(lambda: want in log(), timeout); took = time.time() - t0
        more = then(r) if ok and then else True
        check("%s: %s" % (name, want), ok and more, (r.log, log()[-500:]))
        t0 = time.time(); code = e.quit(); took = time.time() - t0
        if quits: check("%s: undone at the end (%.1f s)" % (name, took), code == 0 and r.log[-1] == quits and took < 3.2, (code, r.log))
        else: check("%s: quits" % name, code == 0 and took < 3.2, (code, took))
    finally: e.quit(); r.close()

is_open = "Port %d is open on the router" % PORT
try:
    case("NAT-PMP", "ok", "ok", is_open + " (NAT-PMP)", lambda r: not any("search" in l for l in r.log), quits="pmp unmap")
    case("NAT-PMP, another port", "other", None, "Open on the router as port %d (NAT-PMP)" % (PORT + 1000), quits="pmp unmap")
    case("NAT-PMP, noise", "junk", None, is_open + " (NAT-PMP)", quits="pmp unmap")
    case("NAT-PMP refuses", "refuse", None, "The router refused (error 2)", timeout=15)
    case("only PCP", "pcp", None, "The router speaks only PCP", timeout=15)
    case("silent, then UPnP", "silent", "ok", is_open + " (UPnP)", lambda r: r.log[-1] == "map same->127.0.0.1:%d 3600 /ctl" % PORT and len([l for l in r.log if "pmp" in l]) == 4, quits="unmap %d" % PORT)
    case("nobody", None, None, "The router did not answer", timeout=15)
    case("UPnP, relative", None, "relative", is_open + " (UPnP)", lambda r: r.log[-1].endswith("/d/ctl"), quits="unmap %d" % PORT)
    case("UPnP, PPP", None, "ppp", is_open + " (UPnP)", quits="unmap %d" % PORT)
    case("UPnP, port taken", None, "conflict", "as port ", lambda r: r.log[-1].startswith("map random"))
    case("UPnP, no leases", None, "permanent", is_open + " (UPnP)", lambda r: " 0 /ctl" in r.log[-1])
    case("UPnP refuses", None, "refuse", "The router refused (error 606)")
    case("UPnP, another port of it", None, "other port", is_open + " (UPnP)")
    case("UPnP, an address elsewhere", None, "elsewhere", "The router did not answer", lambda r: not any("GET" in l for l in r.log), timeout=15)
    case("UPnP, a redirect", None, "redirect", "The router did not answer", lambda r: "GET /stolen" not in r.log, timeout=15)
    case("UPnP, 1 MB", None, "huge", "The router did not answer", timeout=15)
    case("UPnP, cut off", None, "broken", "The router did not answer", timeout=15)

    case("a short lease is asked for again after a minute", "short", None, is_open + " (NAT-PMP)",
         lambda r: wait(lambda: len([l for l in r.log if "pmp map" in l]) == 2, 75), quits="pmp unmap")

    # ---- what others hear, and the switch ----
    import subprocess
    tr = subprocess.Popen([sys.executable, "tracker.py", str(TRACKER)], stdout=open("homep.tracker", "w"))
    r = Router("other", None); e = engine()
    try:
        time.sleep(1)
        subprocess.run([sys.executable, "mktorrent.py", work + "/s.torrent", "256", "http://127.0.0.1:%d/announce" % TRACKER, "seed/small.bin"], stdout=subprocess.DEVNULL)
        e.send(cmd="add", src=work + "/s.torrent")
        check("the tracker hears of the router's port", wait(lambda: ":%d " % (PORT + 1000) in open("homep.tracker").read()), open("homep.tracker").read())
        e.send(cmd="set", s={"map": 0})
        check("switched off: undone, the own port again", wait(lambda: r.log[-1] == "pmp unmap" and re.search(":%d [a-z-]+ left=\\d+ swarm=\\d\n$" % PORT, open("homep.tracker").read()) is not None), (r.log, open("homep.tracker").read()))
        n = len(r.log); e.send(cmd="set", s={"map": 1})
        check("switched on again", wait(lambda: len(r.log) > n and "map" in r.log[-1]), r.log)
        r.close(); e.quit()
    finally: e.quit(); r.close(); tr.kill(); tr.wait(); os.remove("homep.tracker")
    e = engine(fake=False); time.sleep(3); e.quit()
    check("with --listen the real router is left alone", "portmap" not in log(), log())
finally:
    if not failed: shutil.rmtree(work, ignore_errors=True)
sys.exit(failed > 0)
