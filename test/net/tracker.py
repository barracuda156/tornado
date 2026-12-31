#!/usr/bin/env python3
"""Local tracker for tests: tracker.py PORT  (HTTP and UDP on the same port)"""
import http.server, os, socket, socketserver, struct, sys, threading, time, urllib.parse

swarms = {}
lock = threading.Lock()

def announce(h, ip, port, event, left):
    with lock:
        s = swarms.setdefault(h, {})
        if event == "stopped":
            s.pop((ip, port), None)
        else:
            s[(ip, port)] = time.time()
        print(f"{time.time():.1f} {h.hex()[:8]} {ip}:{port} {event or '-'} left={left} swarm={len(s)}", flush=True)
        return b"".join(socket.inet_aton(i) + struct.pack(">H", p) for i, p in s if (i, p) != (ip, port))

class H(http.server.BaseHTTPRequestHandler):
    def do_GET(self):
        q = dict((k, v) for k, _, v in (x.partition("=") for x in self.path.partition("?")[2].split("&")))
        peers = announce(urllib.parse.unquote_to_bytes(q["info_hash"]), self.client_address[0], int(q["port"]),
                         q.get("event", ""), q["left"])
        b = b"d8:completei3e10:incompletei4e8:intervali60e5:peers%d:%se" % (len(peers), peers)
        self.send_response(200)
        self.send_header("Content-Length", str(len(b)))
        self.end_headers()
        self.wfile.write(b)
    def log_message(self, *a):
        pass

class S(socketserver.ThreadingMixIn, http.server.HTTPServer):
    daemon_threads = True

def udp(port):
    s = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
    s.bind(("127.0.0.1", port))
    ids = set()
    while True:
        d, a = s.recvfrom(2048)
        if len(d) < 16:
            continue
        act, tid = struct.unpack(">II", d[8:16])
        if act == 0:
            c = os.urandom(8)
            ids.add(c)
            s.sendto(struct.pack(">II", 0, tid) + c, a)
        elif act == 1 and d[:8] in ids:
            left = struct.unpack(">Q", d[64:72])[0]
            ev = struct.unpack(">I", d[80:84])[0]
            port_ = struct.unpack(">H", d[96:98])[0]
            peers = announce(d[16:36], a[0], port_, ["", "completed", "started", "stopped"][ev], f"{left} udp")
            s.sendto(struct.pack(">IIIII", 1, tid, 60, 4, 3) + peers, a)
        else:
            s.sendto(struct.pack(">II", 3, tid) + b"bad connection id", a)

port = int(sys.argv[1])
threading.Thread(target=udp, args=(port,), daemon=True).start()
S(("127.0.0.1", port), H).serve_forever()
