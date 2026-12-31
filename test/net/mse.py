"""Message Stream Encryption for the tests, both sides, with ways to do it wrong."""
import hashlib, os, socket, struct

P = int("FFFFFFFFFFFFFFFFC90FDAA22168C234C4C6628B80DC1CD129024E088A67CC74020BBEA63B139B22514A08798E3404DD"
        "EF9519B3CD3A431B302B0A6DF25F14374FE1356D6D51C245E485B576625E7EC6F44C42E9A63A36210000000000090563", 16)
VC = bytes(8)

def H(*a): return hashlib.sha1(b"".join(a)).digest()
def xor(a, b): return bytes(x ^ y for x, y in zip(a, b))

class RC4:
    def __init__(self, key):
        s, j = list(range(256)), 0
        for i in range(256):
            j = (j + s[i] + key[i % len(key)]) & 255
            s[i], s[j] = s[j], s[i]
        self.s, self.i, self.j = s, 0, 0
        self(bytes(1024))
    def __call__(self, d):
        s, i, j, out = self.s, self.i, self.j, bytearray(d)
        for k in range(len(out)):
            i = (i + 1) & 255; a = s[i]; j = (j + a) & 255; b = s[j]
            s[i] = b; s[j] = a
            out[k] ^= s[(a + b) & 255]
        self.i, self.j = i, j
        return bytes(out)

class Conn:
    """A socket with a cipher for each direction."""
    def __init__(self, s): self.s, self.rin, self.rout, self.buf = s, None, None, b""
    def raw(self, n):
        while len(self.buf) < n:
            d = self.s.recv(65536)
            if not d: raise ConnectionError("closed")
            self.buf += d
        d, self.buf = self.buf[:n], self.buf[n:]
        return d
    def recv(self, n): d = self.raw(n); return self.rin(d) if self.rin else d
    def send(self, d): self.s.sendall(self.rout(d) if self.rout else d)
    def until(self, mark, limit=2000):
        n = 0
        while self.buf[n:n + len(mark)] != mark:
            if len(self.buf) < n + len(mark):
                d = self.s.recv(65536)
                if not d: raise ConnectionError("closed")
                self.buf += d
            else: n += 1
            if n > limit: raise ConnectionError("no mark")
        self.buf = self.buf[n + len(mark):]
        return n

def keys():
    x = int.from_bytes(os.urandom(20), "big")
    return x, pow(2, x, P).to_bytes(96, "big")

def dial(s, skey, ia, mode="", provide=2):
    """The side that connects. Returns a Conn, and what the other side chose."""
    c = Conn(s)
    x, y = keys()
    if mode == "badkey": y = (1).to_bytes(96, "big")
    s.sendall(y + os.urandom({"pad512": 512, "pad513": 513}.get(mode, 77)))
    S = pow(int.from_bytes(c.raw(96), "big"), x, P).to_bytes(96, "big")
    out, inn = RC4(H(b"keyA", S, skey)), RC4(H(b"keyB", S, skey))
    name = os.urandom(20) if mode == "badskey" else H(b"req2", skey)
    padc = os.urandom({"pad512": 512, "pad513": 513}.get(mode, 0))
    first = H(b"req1", S) + xor(name, H(b"req3", S)) + out(
        (b"\1" * 8 if mode == "badvc" else VC) + struct.pack(">IH", provide, len(padc)) + padc + struct.pack(">H", 0 if mode == "noia" else len(ia)))
    if mode == "noia": s.sendall(first)
    elif mode == "iasplit":
        s.sendall(first)
        for b in ia: s.sendall(out(bytes([b])))
    else: s.sendall(first + out(ia))
    c.until(inn(VC))
    sel, pad = struct.unpack(">IH", inn(c.raw(6)))
    inn(c.raw(pad))
    if sel == 2: c.rin, c.rout = inn, out
    if mode == "noia": s.sendall(out(ia))
    return c, sel

def answer(s, skey, mode="", select=0):
    """The side that is dialed. Returns a Conn whose first bytes are the other's handshake."""
    c = Conn(s)
    ya = c.raw(96)
    x, y = keys()
    s.sendall(y + os.urandom({"pad512": 512, "pad513": 513}.get(mode, 33)))
    S = pow(int.from_bytes(ya, "big"), x, P).to_bytes(96, "big")
    c.until(H(b"req1", S))
    assert xor(c.raw(20), H(b"req3", S)) == H(b"req2", skey), "wrong torrent"
    inn, out = RC4(H(b"keyA", S, skey)), RC4(H(b"keyB", S, skey))
    vc, provide, pad = struct.unpack(">8sIH", inn(c.raw(14)))
    assert vc == VC
    inn(c.raw(pad))
    ia = inn(c.raw(struct.unpack(">H", inn(c.raw(2)))[0]))
    sel = select or (2 if provide & 2 else 1)
    padd = os.urandom({"pad512": 512, "pad513": 513}.get(mode, 0))
    s.sendall(out((b"\1" * 8 if mode == "badvc" else VC) + struct.pack(">IH", sel, len(padd)) + padd))
    if sel == 2: c.rin, c.rout = inn, out
    c.provide, c.ia = provide, ia
    return c
