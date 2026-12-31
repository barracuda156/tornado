# Design

## Two processes

The application (`src/gui`) only draws and sends commands. It starts `tornado --engine` and
talks to it over two pipes: a 4-byte length, then a bencoded dictionary (`src/proto/ipc.ml`).
A dialog or a slow redraw cannot hold up a transfer. If the application dies, the engine sees
the end of the pipe, saves and leaves. If the engine dies, the application starts it again.

The engine is one thread around one `poll` call (`loop.ml`), which also serves libcurl. Only
three things run on other threads, all in C: DNS lookups, closing files and flushing them.

## Large files

OCaml's `int` has 31 bits on 32-bit machines, and a string cannot be larger than 16 MB. So
positions and sizes are `int64`, no buffer holds a whole piece, and a block goes from the
network buffer to its place in the file at once (`storage.ml`). Pieces are hashed as their
blocks arrive in order; the rest is read back from the file.

HFS+ has no sparse files. Writing far beyond the end is quick, but the system fills the hole
with zeros when the file is closed or flushed: 34 s for 12 GB on a G5. Hence files are closed on
a thread, and a new piece is not chosen more than 256 MB beyond the end of its file unless a peer
has nothing nearer (`Torrent.reach`). Web downloads take consecutive ranges of 32 MB.

## Resuming

Each transfer has a small `.item` file, replaced atomically every 5 s while something changes. It
holds the finished pieces, the blocks of unfinished pieces, the size and time of every file, and
the time the system was started.

| Since the last run | What is trusted |
|---|---|
| Stopped normally; sizes and times of the files are the same | the record |
| Tornado crashed, the system did not restart | the record; the system still wrote the data |
| The system crashed, or a file was changed | nothing: all files are checked |
| The record is missing, the files are there | nothing: all files are checked |
| All files are missing | the transfer stops and says so, for example when a disk is not attached |

Web downloads have no checksums. After a crash of the system they go back to the last position
that was flushed to the disk (once a minute). `If-Range` detects a file that changed on the
server; the download then starts over.

## Choosing files

Each file has a priority, and a piece has the highest of its files. A piece that is wanted for one
file often holds the start or the end of a neighbour that is not. These bytes go to a hidden file,
`.tornado.parts` in the torrent's folder, so that no file appears that was not asked for, and the
piece can be checked and passed on to others. When such a file is chosen later, its bytes are
moved to their place once the rest of it is there. A file that already has data keeps it when it is
deselected.

Trackers are told what is missing from the whole torrent, so a partial copy is never counted as
complete. Peers learn from `upload_only` that we want nothing more.

## Web servers

A web seed (BEP 19) gets a run: a row of missing pieces, at most 32 MB, fetched in order with one
request per file (`webseed.ml`). libcurl collects up to 512 KB, the engine takes it from there as
the speed limit allows, and a full buffer pauses the request. Everything after that is the same as
for a peer: the write goes through `storage.ml`, and the piece is hashed as it arrives.

Peers do not see the pieces of a run. When a peer has nothing left to ask for, the run gives it
the end of its row, divided by the speeds of both. The last piece moves to the side that finishes
it sooner.

A server is dropped until the next start when it sends a piece with a wrong hash, cannot send
parts of a file, or fails six times without a finished piece in between. At most 2 connections go
to a server, 4 to the servers of a torrent, 16 in all.

## Encryption

Message Stream Encryption hides the protocol from simple filters. It does not prove who the peer
is. A is the side that dialed; numbers are big-endian; `H` is SHA-1; `S` is the shared secret of a
Diffie-Hellman exchange with the usual 768-bit prime and the generator 2.

| | |
|---|---|
| A to B | `Ya` (96 bytes), 0 to 512 random bytes |
| B to A | `Yb` (96 bytes), 0 to 512 random bytes |
| A to B | `H("req1", S)`, `H("req2", hash) xor H("req3", S)`, then encrypted: 8 zero bytes, `offer` (4 bytes; 1: plain, 2: RC4), length of the padding (2 bytes), padding, length of what follows (2 bytes), the first bytes of the stream |
| B to A | encrypted: 8 zero bytes, the choice (4 bytes), length of the padding (2 bytes), padding |

The ciphers are RC4 with the keys `H("keyA", S, hash)` for what A sends and `H("keyB", S, hash)` for
what B sends, without their first 1024 bytes. After that the stream is encrypted or plain, as
chosen. `S` is 96 bytes long, with leading zeros. A finds the end of B's padding by the encrypted
zero bytes, B finds the end of A's by `H("req1", S)`.

Each side computes two powers, 2.3 ms each on a G5, in the engine's one thread. Therefore at most
40 a second are computed, the rest wait in a queue of 64, and an address can have two unfinished
handshakes. A flood of connections does not slow down a transfer measurably.

With "preferred" a peer is dialed encrypted first and, when it hangs up, plain after a second. With
"allowed" it is the other way round.

## The port

`portmap.ml` asks the default gateway for the port, by NAT-PMP and then by UPnP, for an hour at a
time, and renews it after half of that. It talks to the gateway only: descriptions and control
addresses elsewhere are refused, and redirects are not followed. The gateway and our own address
are looked at every 15 s, so a move to another network is noticed. The port is given back at the
end. If the router chose another number, trackers and peers are told that one. With `--listen`,
or on a computer with a public address, nothing is asked.

## Names

A torrent never writes outside its folder. If a file with its name exists but shares no piece with
it, the torrent gets another name, so a file of the user is not overwritten.
