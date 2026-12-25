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

## Names

A torrent never writes outside its folder. If a file with its name exists but shares no piece with
it, the torrent gets another name, so a file of the user is not overwritten.
