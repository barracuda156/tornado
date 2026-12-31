#!/usr/bin/env python3
"""httpd.py PORT DIR: an awkward web server. The first path element is the behaviour:
/ok/F        ranges, ETag          /norange/F  whole file only
/drop/F      ranges, every reply is cut after 3 MB
/dropno/F    no ranges, the first two replies are cut
/two/F       at most 2 connections at a time, else 503
/one/F       second connection gets 403
/chunked/F   no length             /changing/F the ETag and content change after 2 requests
/name/F      Content-Disposition   /redir/F    redirect to /ok/F
/flaky/F     every other request gets 503
/slow/F      200 KB/s per connection   /mid/F 4 MB/s"""
import email.utils, http.server, os, re, socketserver, sys, threading, time, urllib.parse

root = sys.argv[2]
count, live, lock = {}, {}, threading.Lock()

class H(http.server.BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"
    def do_GET(self):
        mode, name = self.path.lstrip("/").split("/", 1)
        name = urllib.parse.unquote(name.partition("?")[0])
        with lock:
            n = count[mode] = count.get(mode, 0) + 1
            live[mode] = live.get(mode, 0) + 1
        try:
            self.serve(mode, name, n)
        except (BrokenPipeError, ConnectionResetError):
            self.close_connection = True
        finally:
            with lock: live[mode] -= 1

    def fail(self, code):
        self.send_response(code); self.send_header("Content-Length", "0"); self.end_headers()

    def serve(self, mode, name, n):
        rng = self.headers.get("Range")
        print(f"{time.time():.1f} {mode} #{n} live={live[mode]} range={rng} if={self.headers.get('If-Range')}", flush=True)
        if mode == "redir":
            self.send_response(302); self.send_header("Location", "/ok/" + urllib.parse.quote(name))
            self.send_header("Content-Length", "0"); self.end_headers(); return
        if (mode == "two" and live[mode] > 2) or (mode == "flaky" and n % 2 == 1): return self.fail(503)
        if mode == "one" and live[mode] > 1: return self.fail(403)
        path = os.path.join(root, name)
        if not os.path.exists(path): return self.fail(404)
        tag, xor = '"v1"', 0
        if mode == "changing" and n > 2: tag, xor = '"v2"', 255
        size = os.path.getsize(path)
        start, end, code = 0, size, 200
        ifr = self.headers.get("If-Range")
        if rng and mode not in ("norange", "dropno", "chunked") and (not ifr or ifr == tag):
            m = re.match(r"bytes=(\d+)-(\d*)$", rng)
            start = int(m[1]); end = min(size, int(m[2]) + 1 if m[2] else size); code = 206
            if start >= size: return self.fail(416)
        self.send_response(code)
        if code == 206: self.send_header("Content-Range", f"bytes {start}-{end-1}/{size}")
        self.send_header("ETag", tag)
        self.send_header("Last-Modified", email.utils.formatdate(os.path.getmtime(path), usegmt=True))
        if mode == "name": self.send_header("Content-Disposition", "attachment; filename=\"x\"; filename*=UTF-8''na%C3%AFve%20name.bin")
        if mode == "chunked": self.send_header("Transfer-Encoding", "chunked")
        else: self.send_header("Content-Length", str(end - start))
        self.end_headers()
        cut = 3 << 20 if mode == "drop" or (mode == "dropno" and n < 3) else None
        with open(path, "rb") as f:
            f.seek(start); left = end - start; sent = 0
            while left:
                b = f.read(min(65536, left))
                if xor: b = bytes(c ^ xor for c in b)
                if mode == "chunked": self.wfile.write(b"%x\r\n" % len(b) + b + b"\r\n")
                else: self.wfile.write(b)
                left -= len(b); sent += len(b)
                if mode == "slow": time.sleep(len(b) / 204800)
                if mode == "mid": time.sleep(len(b) / 4e6)
                if cut and sent >= cut and left:
                    self.close_connection = True; self.connection.close(); return
        if mode == "chunked": self.wfile.write(b"0\r\n\r\n")
    def log_message(self, *a): pass

class S(socketserver.ThreadingMixIn, http.server.HTTPServer):
    daemon_threads = True
    request_queue_size = 64

S(("127.0.0.1", int(sys.argv[1])), H).serve_forever()
